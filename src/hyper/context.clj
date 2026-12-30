(ns ^:no-doc hyper.context
  "Request context and dynamic vars for hyper applications.

   Lives in a low-level namespace so that both render.clj and core.clj
   can reference these vars without circular dependencies."
  (:require [taoensso.telemere :as t]))

;; Dynamic var to hold current request context
(def ^:dynamic *request* nil)

;; Per-render action counter. Bound to (atom 0) before each render so that
;; deterministic render functions produce the same action IDs every time,
;; enabling effective brotli streaming compression.
(def ^:dynamic *action-idx* nil)

;; The region whose body is rendering: the page, an h/reactive or h/async
;; region, or a view.  nil outside a render.  Each region body binds its own
;; (see `child-region`); a view's setup and a middleware layer bind the same
;; region with another collector or owner (see `region-with`).
;;
;; - :path        key-path of the enclosing keyed regions.  A keyed region adds
;;                its key token, so a nested region's `:key` only has to be
;;                unique among its siblings (its id is the full path).
;; - :scope       names the region, view or page in its views' ids: a view's
;;                id is its scope plus its :key, or plus its position among
;;                the scope's unkeyed views.
;; - :counter     an atom counting those positions.  A partial render of a
;;                region starts it again in the region's scope, so it numbers
;;                its views exactly as the full render did.
;; - :watches     while a view's setup or render runs, the collector (see
;;                hyper.subview/add-view-watch!) h/watch! adds its source to,
;;                making it a dep of the view instead of watching it for the
;;                page.  Else nil.
;; - :registered  an atom of the ids of the subviews the region registers, at
;;                any depth (a nested region's are added to its parent's when
;;                its body finishes).  nil at the root.
;; - :dep-paths   a volatile of the app-state* cursor paths the region's deps
;;                and those of the regions enclosing it cover.  Reads at or
;;                under them re-render the region, so they need not subscribe
;;                the page.
;; - :owner       owner of the mount-scoped subviews (h/watch!, h/spawn!)
;;                registered during setup/mount: `:page` for the leaf route
;;                handler, `[:mw idx]` for a `:render-middleware` layer, or
;;                `[:view sid]` for a view.  A leaf page remounts without
;;                tearing down what an enclosing middleware that stayed
;;                mounted owns.
(defrecord Region [path scope counter watches registered dep-paths owner])

(def ^:dynamic *region* nil)

(defn root-region
  "The region a render starts in: the page."
  []
  (->Region [] "page" (atom 0) nil nil (volatile! #{}) :page))

(defn child-region
  "A region for a body drawn in `parent` (a region or nil): at `path`, its
   views scoped by `scope`.  `opts`:
   - :watches    its h/watch! collector (not inherited);
   - :dep-paths  the cursor paths it covers, instead of `parent`'s;
   - :owner      its mount owner, instead of `parent`'s."
  [parent path scope {:keys [watches dep-paths owner]}]
  (->Region path scope (atom 0) watches (atom #{})
            (volatile! (or dep-paths (some-> parent :dep-paths deref) #{}))
            (or owner (:owner parent :page))))

(defn region-with
  "`region` (the root when nil) with the fields in `m` replaced.  Shares its
   counter, registered ids and covered paths."
  [region m]
  (merge (or region (root-region)) m))

(defn region-path
  "The current region's path."
  []
  (if-let [r *region*] (:path r) []))

(defn region-dep-paths
  "The cursor paths the current region covers."
  []
  (if-let [r *region*] @(:dep-paths r) #{}))

(defn mount-owner
  "The current mount owner (see `*region*`)."
  []
  (if-let [r *region*] (:owner r) :page))

(defn view-watches
  "The current view's h/watch! collector, or nil outside a view."
  []
  (some-> *region* :watches))

;; Datastar signal values the client sent with the action, during
;; action execution.  Bound to a keyword-keyed map by the action handler
;; so that Signal/deref can return the live client-side value.  nil
;; outside of an action context (i.e. during render).
(def ^:dynamic *signals* nil)

;; Accumulator for signal declarations emitted during a render pass.
;; Bound to (atom []) before each render so that (h/signal ...) and
;; (h/local-signal ...) can register themselves for HTML injection.
;; Each entry is a map with :html-name, :default-val, and :local? keys.
(def ^:dynamic *declared-signals* nil)

;; Accumulator for action IDs registered during a render pass.
;; Bound to (atom #{}) before each render so that register-action!
;; can track which action IDs are live.  After render, stale actions
;; (present in the previous cycle but absent from this one) are removed
;; in a single atomic swap — no cleanup-before-render gap needed.

;; The actions a render pass registered, as {action-id action-data}.
;; Bound to (atom {}) before each render; stored afterwards under the
;; render's version, so a click resolves its action id against the render
;; it was made on (see hyper.actions/record-render!).
(def ^:dynamic *rendered-actions* nil)

;; Set of app-state* cursor full-paths dereferenced outside of any enclosing
;; reactive/async region's :deps during a render.  Bound to (atom #{}) in
;; render-bindings and partial-render-bindings.
(def ^:dynamic *page-cursor-paths* nil)

;; Map of each path in *page-cursor-paths* to the value its first read
;; returned.  Bound to (atom {}) in partial-render-bindings only: a partial
;; render reads live state, so this is what it saw (see
;; hyper.watch/catch-up-page-paths!).  A full render reads its overlay's
;; snapshot instead.
(def ^:dynamic *page-cursor-values* nil)

;; The ids of the view instances drawn by the current render, so two with
;; one :key in a scope are an error even when their elements' ids differ.
;; A java.util.Set, added to as each instance renders.
(def ^:dynamic *view-instance-ids* nil)

;; Class names of fns that hiccup calls like ordinary fns when they head a
;; vector, instead of mounting them as views (defc's server render fns).
(defonce plain-fn-classes (atom #{}))

(defn mark-plain-fn!
  "Make `[f & args]` in hiccup mean `(apply f args)` rather than a view."
  [f]
  (swap! plain-fn-classes conj (.getName (class f)))
  f)

(defn plain-fn?
  [f]
  (contains? @plain-fn-classes (.getName (class f))))

(defn- path-covered?
  "True when any path in `dep-paths` is a prefix of `path`."
  [dep-paths path]
  (let [n (count path)]
    (boolean
      (some (fn [dep]
              (let [dn (count dep)]
                (and (<= dn n)
                     (= dep (subvec path 0 dn)))))
            dep-paths))))

(defn record-cursor-read!
  "Record `full-path` in `*page-cursor-paths*` when rendering and reading a
   cursor backed by the active request's `app-state*`, unless covered by an
   enclosing region's `:deps`, and its first `value` in
   `*page-cursor-values*` when that is bound."
  [parent-atom full-path value]
  (when-let [acc *page-cursor-paths*]
    (when (and (identical? parent-atom (:hyper/app-state *request*))
               (not (path-covered? (region-dep-paths) full-path)))
      (swap! acc conj full-path)
      (when-let [vals *page-cursor-values*]
        (when-not (contains? @vals full-path)
          (swap! vals assoc full-path value))))))

;; State overlay for cursor read/write indirection.
;;
;; When non-nil, a map with:
;;   :state*  — shadow atom serving cursor reads / read-your-writes
;;   :ops*    — atom [] of ordered mutations (not values):
;;                {:kind :update :path p :f g}
;;                {:kind :reset  :path p :value v}
;;                {:kind :cas    :path p :old o :new n}
;;                {:kind :init   :path p :value v}   ;; set only if p absent
;;   :owner   — the Thread that created the overlay (see ownership below)
;;
;; Bound during render (read consistency) and inside `batch` (atomicity).
;; Cursors use the overlay when it's bound AND owned by the current thread;
;; otherwise they hit app-state* directly.  At the boundary the op-log is
;; replayed onto the live atom via `flush-overlay!` — replaying operations
;; (not absolute values) lets a swap!/update-style write compose with a
;; concurrent same-path write instead of clobbering it; reset! still
;; overwrites by design.  The flush iterates to a fixpoint: cursor writes
;; made by watch callbacks reacting to a phase are buffered and applied as
;; subsequent atomic phases rather than dropped (see `flush-overlay!`).
;; nil during action execution (without batch).
;;
;; Thread ownership: `future`, `send-off`, fibers, etc. convey dynamic
;; bindings, so background work spawned from a render/batch would inherit
;; an overlay whose boundary may already have flushed — silently routing
;; its writes into dead state.  The :owner stamp guards against this; see
;; `current-overlay`.
(def ^:dynamic *state-overlay* nil)

(defn current-overlay
  "Return the bound state overlay, but only when the current thread created
   it.  An overlay seen on any other thread is a conveyed binding (future /
   send-off / fiber spawned inside a render or batch) — treat it as absent
   so cursor reads/writes hit the live app-state directly.

   Future extension: a sanctioned `bound-fn`-style opt-in could let work
   on another thread deliberately participate in the owner's overlay by
   adopting its :owner; until then, ownership is strictly single-thread."
  []
  (when-let [overlay *state-overlay*]
    (when (identical? (:owner overlay) (Thread/currentThread))
      overlay)))

(defn- missing-session?
  "Whether `path` is in a session that `state` holds no entry for."
  [state path]
  (and (= :sessions (first path))
       (not (contains? (:sessions state) (second path)))))

(defn apply-ops
  "Replay an ordered op-log against a state value, returning the new state.
   :update applies its fn to the current value (composing with concurrent
   writes), :reset overwrites the path, :cas writes only when the value
   still equals the expected old, :init writes only when the path is still
   absent (a default-init that yields to any concurrent write, including one
   that set the path to nil).  An op in a session the state holds no entry
   for does nothing.  Pure — runs inside flush-overlay!'s swap!, so
   op fns must be side-effect free, as with clojure.core/swap!."
  [state ops]
  (reduce (fn [s {:keys [kind path] :as op}]
            (if (missing-session? s path)
              s
              (case kind
                :update (update-in s path (:f op))
                :reset  (assoc-in s path (:value op))
                :cas    (if (= (get-in s path) (:old op))
                          (assoc-in s path (:new op))
                          s)
                :init   (if (identical? ::absent (get-in s path ::absent))
                          (assoc-in s path (:value op))
                          s))))
          state
          ops))

(declare ^:dynamic *render-guard*)

(def ^:private max-flush-phases
  "Ceiling on reactive flush phases before flush-overlay! throws — a watch
   cycle whose values never reach a fixpoint would otherwise loop forever."
  100)

(defn flush-overlay!
  "Replay the current overlay's op-log onto the live atom, iterating to a
   fixpoint.  All ops buffered before the call land in the first swap!, so
   user write-pairs stay atomic.  Watch callbacks that run during a phase's
   notifications and write cursors append new ops; each batch of appended
   ops is applied as the next atomic phase until the log drains.  The render
   guard is released for the duration — the render body has already been
   judged, and reaction writes are applied rather than dropped, so they are
   not render effects.  Throws when the log keeps growing past
   `max-flush-phases` (a non-converging write cycle).  A write to a session
   that no longer exists is dropped with a warning.  Afterwards the overlay
   is unbound for the rest of the enclosing binding (even when nothing was
   recorded), so later reads see live state and later writes are not lost
   to a log that is never replayed.  No-op when the calling thread doesn't
   own the overlay."
  [app-state*]
  (when-let [{:keys [ops*]} (current-overlay)]
    (binding [*render-guard* nil]
      (loop [applied 0
             phase   1]
        (let [ops     @ops*
              pending (subvec ops applied)]
          (when (seq pending)
            (when (> phase max-flush-phases)
              (throw (ex-info (str "flush-overlay! did not converge after "
                                   max-flush-phases " phases — a cursor watch "
                                   "keeps writing on every phase (write cycle?)")
                              {:hyper/flush-phases (dec phase)
                               :hyper/pending-ops  (mapv #(select-keys % [:kind :path])
                                                         pending)})))
            (let [[before] (swap-vals! app-state* apply-ops pending)]
              (doseq [{:keys [kind path]} pending
                      :when               (and (not= :init kind) (missing-session? before path))]
                (t/log! {:level :warn
                         :id    :hyper.warn/session-cursor-write-dropped
                         :data  {:hyper/session-id (second path) :hyper/path path}
                         :msg   "Session cursor write to a session that no longer exists was dropped"})))
            (recur (count ops) (inc phase))))))
    ;; The overlay is spent: its snapshot is stale and its log is never
    ;; replayed again.  Unbind it so code after the flush (e.g. wiring
    ;; subview watches) reads and writes the live atom.
    (set! *state-overlay* nil)))

;; The :as name of the currently executing action, or nil when outside
;; an action context or when the action was not given an :as name.
;; Bound by the action handler in server.clj so that utility functions
;; called from within actions can identify which action is running
;; without the caller having to pass the name explicitly.
;;
;; Example:
;;   (h/action {:as "delete-user"}
;;     (audit! context/*action-name*)  ;; => "delete-user"
;;     (delete-user! id))
(def ^:dynamic *action-name* nil)

;; Accumulator for subview IDs registered during a render pass (reactive
;; regions and, in future, other managed sub-regions).  Bound to (atom #{})
;; before each full render so the subview registry can track which subviews
;; are live.  After render, stale subviews (present in the previous cycle but
;; absent from this one) are swept — their watches are removed, dep refcounts
;; released, and any :unmount run.
(def ^:dynamic *registered-subview-ids* nil)

(defn note-registered!
  "Record subview `sid` as registered by the current render and region."
  [sid]
  (some-> *registered-subview-ids* (swap! conj sid))
  (some-> *region* :registered (swap! conj sid)))

;; Map of {sid spec} for render-scoped subviews registered during a full
;; render, committed to app-state* in a single swap at the end of render-tab.
;; Bound to (atom {}) in render-bindings; nil during partial renders.
(def ^:dynamic *pending-subviews* nil)

;; Volatile boolean set to true when the current render hit an error boundary
;; (page handler, realization, serialization, title, or head). Bound in
;; render-bindings so lifecycle/render-page and render/render-tab share it
;; without changing render-page's return shape.
(def ^:dynamic *render-errored* nil)

(defn mark-render-errored!
  "Record that the active render hit an error boundary."
  []
  (some-> *render-errored* (vreset! true))
  nil)

(defn render-errored?
  "True when the active render hit an error boundary."
  []
  (boolean (some-> *render-errored* deref)))

;; Render purity guard (see the full commentary near the guard fns below).
;; Defined here so the render-binding builders can reference it.
(def ^:dynamic *render-guard* nil)

(defn make-guard
  "Create a fresh render-guard atom at the given level (:warn, :error, or
   :off).  Starts in :deferred mode."
  [level]
  (atom {:mode :deferred :level (or level :warn) :events []}))

(defn render-bindings
  "Build the thread-binding map for a full render context.
   Includes a state overlay snapshot so cursor reads/writes are isolated.
   Returns a map suitable for `push-thread-bindings`."
  [req app-state*]
  {#'*request*                req
   #'*action-idx*             (atom 0)
   #'*region*                 (root-region)
   #'*declared-signals*       (atom [])
   #'*rendered-actions*       (atom {})
   #'*page-cursor-paths*      (atom #{})
   #'*view-instance-ids*      (java.util.concurrent.ConcurrentHashMap/newKeySet)
   #'*registered-subview-ids* (atom #{})
   #'*pending-subviews*       (atom {})
   #'*render-errored*         (volatile! false)
   #'*render-guard*           (make-guard (get @app-state* :render-guard :warn))
   #'*state-overlay*          {:state* (atom @app-state*)
                               :ops*   (atom [])
                               :owner  (Thread/currentThread)}})

(defn partial-render-bindings
  "Build the thread-binding map for a partial (reactive component) render.
   No state overlay — reads/writes go directly to the live atom."
  [req]
  {#'*request*                req
   #'*action-idx*             (atom 0)
   #'*region*                 (root-region)
   #'*declared-signals*       (atom [])
   #'*rendered-actions*       (atom {})
   #'*page-cursor-paths*      (atom #{})
   #'*page-cursor-values*     (atom {})
   #'*view-instance-ids*      (java.util.concurrent.ConcurrentHashMap/newKeySet)
   #'*registered-subview-ids* (atom #{})
   ;; Partial reactive renders have no setup phase — the body is a pure
   ;; render fn, so the guard is active immediately.
   #'*render-guard*           (let [app-state* (:hyper/app-state req)
                                    level      (when app-state*
                                                 (get @app-state* :render-guard :warn))]
                                (doto (make-guard level)
                                  (swap! assoc :mode :active)))
   #'*state-overlay*          nil})

(defn require-context!
  "Extract and validate the request context from *request*.
   Throws if called outside a request context or if required keys are missing.
   Returns a map with :session-id, :tab-id, :app-state*, and :router.
   :session-id is the tab's current session, or the request's when the tab
   has none."
  [caller-name]
  (when-not *request*
    (throw (ex-info (str caller-name " called outside request context") {})))
  (let [tab-id     (:hyper/tab-id *request*)
        app-state* (:hyper/app-state *request*)]
    (when-not app-state*
      (throw (ex-info "No app-state in request" {:request *request*})))
    ;; A request bound before the session was rotated still names the old id.
    {:session-id (or (get-in @app-state* [:tabs tab-id :session-id])
                     (:hyper/session-id *request*))
     :tab-id     tab-id
     :app-state* app-state*
     :router     (:hyper/router *request*)}))

(defn render-target!
  "The tab id and app-state atom of the current request, as
   `[tab-id app-state*]`: what `require-context!` returns, without the
   session id.  Throws as it does."
  [caller-name]
  (let [req *request*]
    (when-not req
      (throw (ex-info (str caller-name " called outside request context") {})))
    (let [app-state* (:hyper/app-state req)]
      (when-not app-state*
        (throw (ex-info "No app-state in request" {:request req})))
      [(:hyper/tab-id req) app-state*])))

(defn context-request
  "Build the hyper request-context map for `tab-id`: :hyper/session-id,
   :hyper/tab-id, :hyper/app-state, :hyper/router, :hyper/route, and
   :hyper/env. Route, env, and (2-arity) session-id come from the tab record;
   router from app-state."
  ([app-state* tab-id]
   (context-request app-state* tab-id (get-in @app-state* [:tabs tab-id :session-id])))
  ([app-state* tab-id session-id]
   {:hyper/session-id session-id
    :hyper/tab-id     tab-id
    :hyper/app-state  app-state*
    :hyper/router     (get @app-state* :router)
    :hyper/route      (get-in @app-state* [:tabs tab-id :route])
    :hyper/env        (get-in @app-state* [:tabs tab-id :env])}))

(defn teardown-request
  "Build the request-context map for running a tab's teardown (:unmount) fns."
  [app-state* tab-id]
  (context-request app-state* tab-id))

;; ---------------------------------------------------------------------------
;; Render purity guard
;; ---------------------------------------------------------------------------
;;
;; Under the form-1/2/3 ladder, a render fn is a pure function of state:
;; effects (cursor mutation, watch!, async workers) belong in form-2 setup
;; or a form-3 :mount, NEVER in the render phase.  This guard makes that
;; boundary observable — it warns (or, when configured, throws) when an
;; effect runs while a render is in progress.
;;
;; *render-guard* is nil outside of rendering (actions, setup closures,
;; form-3 mount/unmount, background workers) so effects there are silent.
;; During a render it is bound to a guard atom:
;;
;;   {:mode   :deferred | :active   ;; see below
;;    :level  :warn | :error | :off ;; what an offending effect does
;;    :events [ {:kind .. :detail ..} ... ]}
;;
;; The page handler is called once with mode :deferred because we cannot yet
;; tell form-1 (pure body — effects should warn) from a form-2 setup closure
;; (effects are legal) until we see the return value.  Offending effects are
;; buffered into :events during this phase.  Once the form is known the
;; dispatcher either discards the buffer (form-2/3 — setup was legal) via
;; `guard-discard!`, or flushes it as warnings (form-1) via
;; `guard-flush-and-activate!`.  Both transition the mode to :active, under
;; which any further effect (the render body, lazy hiccup realization, a
;; form-2/3 render fn) is judged immediately.
;;
;; (*render-guard* and make-guard are defined earlier in this file so the
;; render-binding builders can reference them.)

(defn- guard-message [{:keys [kind detail]}]
  (str "Effect during render: " (name (or kind :effect))
       (when detail (str " (" detail ")"))
       ". Render functions must be pure — move effects (cursor writes, "
       "watch!, workers) into a form-2 setup closure or a form-3 :mount."))

(defn- emit-guard-event!
  "Emit a single buffered/active guard event according to level."
  [level event]
  (case level
    :off  nil
    :error (throw (ex-info (guard-message event)
                           (assoc event :hyper/render-guard true)))
    ;; default :warn
    (t/log! {:level :warn
             :id    :hyper.warn/effect-in-render
             :data  event
             :msg   (guard-message event)})))

(defn guard-effect!
  "Report an effect (cursor mutation, watch!, …) to the active render guard.
   `kind` is a keyword (e.g. :cursor-mutation, :watch); `detail` is an
   optional string/value for the message.  No-op when no guard is bound or
   the guard level is :off.  In :deferred mode the event is buffered; in
   :active mode it is emitted immediately (warn) or throws (error)."
  ([kind] (guard-effect! kind nil))
  ([kind detail]
   (when-let [g *render-guard*]
     (let [{:keys [mode level]} @g]
       (when (not= level :off)
         (let [event {:kind kind :detail detail}]
           (if (= mode :deferred)
             (swap! g update :events conj event)
             (emit-guard-event! level event))))))))

(defn guard-discard!
  "form-2/3 resolution: the page handler call was a legal setup/construction
   phase, so drop any buffered effects and switch the guard to :active so the
   render fn itself is judged."
  []
  (when-let [g *render-guard*]
    (swap! g assoc :mode :active :events [])))

(defn guard-flush-and-activate!
  "form-1 resolution: the page handler call WAS the render body, so emit any
   buffered effects (warn, or throw on the first when :error) and switch the
   guard to :active for lazy hiccup realization."
  []
  (when-let [g *render-guard*]
    (let [{:keys [level events]} @g]
      (swap! g assoc :mode :active :events [])
      (doseq [event events]
        (emit-guard-event! level event)))))

(defn with-active-guard
  "Run thunk `f` with `*render-guard*` in :active mode (same :level as the
   ambient guard, or unbound when no guard is active)."
  [f]
  (if-let [level (some-> *render-guard* deref :level)]
    (binding [*render-guard* (atom {:mode :active :level level :events []})]
      (f))
    (f)))

(defn run-with-deferred-guard
  "Run thunk `f` under a fresh deferred render guard (same :level as the
   ambient guard) and return `[result local-guard]`."
  [f]
  (let [local-guard (some-> *render-guard* deref :level make-guard)]
    [(binding [*render-guard* local-guard] (f)) local-guard]))

(defn forward-guard-events!
  "Append any events buffered in `local-guard` onto the ambient `*render-guard*`."
  [local-guard]
  (when (and *render-guard* local-guard)
    (when-let [events (seq (:events @local-guard))]
      (swap! *render-guard* update :events into events))))
