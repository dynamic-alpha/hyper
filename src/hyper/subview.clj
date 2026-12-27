(ns ^:no-doc hyper.subview
  "Unified per-tab sub-region lifecycle registry.

   A *subview* is a managed region of a page that owns a slice of lifecycle:
   it subscribes to a set of Watchable `:deps`, optionally renders (the
   reactive case), and is swept when it disappears from the view tree.  This
   is the single mechanism the higher-level subsystems route through:

   - `hyper.reactive` (a render-bearing subview, `:on-change :partial`) —
     re-renders only itself when its deps change.
   - (future) `h/watch!` (a deps-only subview, `:on-change :full`) and
     `h/async` (a `:mount`/`:unmount`-bearing subview) plug into the same
     registry.

   State layout (per tab):
     [:tabs id :subviews        sid] -> the subview spec (see register-subview!)
     [:tabs id :subview-watches sid] -> {watch-key dep} bookkeeping for teardown

   Deps are reference-counted via `hyper.watch` so a source shared across
   subviews/tabs is only disposed when the last consumer releases it.  A
   subview's `:on-change` decides what a dep change triggers: `:partial`
   re-renders just this subview (a targeted Datastar fragment), `:full`
   triggers a full page re-render."
  (:require [clojure.set]
            [clojure.string :as str]
            [dev.onionpancakes.chassis.core :as c]
            [hyper.actions :as actions]
            [hyper.context :as context]
            [hyper.forms :as forms]
            [hyper.protocols :as proto]
            [hyper.signal :as signal]
            [hyper.state]
            [hyper.watch :as watch]
            [taoensso.telemere :as t])
  (:import (hyper.state Cursor)))

;; ---------------------------------------------------------------------------
;; Registry access
;; ---------------------------------------------------------------------------

(def ^:private dep-pending (Object.))
(def ^:private dep-error (Object.))

(defn peek-dep
  "Read `dep`'s current value without blocking, for change detection before
   and after a watch is attached.

   Uses 3-arg non-blocking `deref` for `IBlockingDeref` sources (promises,
   futures, async refs), checks `realized?` for `IPending` sources, and falls
   back to regular `deref` for other `IDeref` sources.  Unrealized sources
   and non-`IDeref` Watchables return a sentinel distinct from any realized
   value (including `nil`)."
  [dep]
  (cond
    (instance? clojure.lang.IBlockingDeref dep)
    (try
      (.deref ^clojure.lang.IBlockingDeref dep 0 dep-pending)
      (catch java.util.concurrent.CancellationException _ [dep-error ::cancelled])
      (catch java.util.concurrent.ExecutionException e [dep-error (.getCause e)])
      (catch Exception e [dep-error e]))

    (instance? clojure.lang.IPending dep)
    (if (and (.isRealized ^clojure.lang.IPending dep)
             (instance? clojure.lang.IDeref dep))
      (try
        (.deref ^clojure.lang.IDeref dep)
        (catch Exception e [dep-error e]))
      dep-pending)

    (instance? clojure.lang.IDeref dep)
    (.deref ^clojure.lang.IDeref dep)

    :else
    dep-pending))

(defn get-subview
  "Retrieve a subview's spec from app-state."
  [app-state* tab-id sid]
  (get-in @app-state* [:tabs tab-id :subviews sid]))

(defn key->token
  "Derive a stable, id-safe token from a region `:key` value.  Simple values
   pass through; anything else collapses to a hash."
  [k]
  (let [s (cond
            (string? k)                 k
            (keyword? k)                (subs (str k) 1)
            (symbol? k)                 (str k)
            (or (integer? k) (uuid? k)) (str k))]
    ;; Tokens must be CSS-identifier-safe — they land in element ids that
    ;; Datastar resolves as `#id`. Anything else collapses to a hex hash.
    (if (and s (re-matches #"[A-Za-z0-9_-]+" s))
      s
      (format "%08x" (bit-and (hash k) 0xffffffff)))))

(defn scoped-id
  "Compose a CSS-safe region id from `prefix`, `tab-id`, the ambient
   region path, and `token`.  A nested region encodes its parent path as a
   hex hash segment rather than a path-joined string, so the id stays a valid
   `#id` selector for Datastar morphing."
  [prefix tab-id token]
  (let [parent (context/region-path)]
    (if (empty? parent)
      (str prefix tab-id "_" token)
      (str prefix tab-id "_" (format "%08x" (bit-and (hash parent) 0xffffffff)) "_" token))))

(defn- element?
  "True when `hiccup` is a single rooted element that can carry an `:id`."
  [hiccup]
  (and (vector? hiccup)
       (keyword? (first hiccup))))

(defn- resolve-region-id
  "Resolve a region's id and ensure the hiccup root carries it as `:id` (the
   morph anchor).  Precedence: `explicit-id` > the root element's `:id` >
   `fallback-id`.  A body that is not a single rooted element (nil, a seq,
   text), or whose root is the element of one of `nested-ids` (a region the
   body drew), is wrapped in a div carrying the id, so the region still has a
   stable anchor of its own for later partial fragments.  The wrapper is
   `display: contents`, so it does not take part in layout.  Returns
   `[id hiccup]`."
  [explicit-id fallback-id nested-ids hiccup]
  (let [[tag & more] (when (element? hiccup) hiccup)
        has-attrs?   (map? (first more))
        attrs        (if has-attrs? (first more) {})
        root-id      (some-> (:id attrs) str)]
    (if (or (not (element? hiccup))
            (contains? (set nested-ids) root-id))
      (let [id      (or explicit-id fallback-id)
            wrapper [:div {:id id :style "display: contents"}]]
        [id (if (nil? hiccup) wrapper (conj wrapper hiccup))])
      (let [children (if has-attrs? (next more) more)
            id       (or explicit-id root-id fallback-id)]
        (if (= id root-id)
          [id hiccup]
          [id (into [tag (assoc attrs :id id)] children)])))))

(defn- merge-root-attrs
  "Merge `attrs` into the attribute map of hiccup's root element, which
   `resolve-region-id` guarantees is a single rooted element."
  [hiccup attrs]
  (let [[tag & more] hiccup
        has-attrs?   (map? (first more))
        existing     (if has-attrs? (first more) {})
        children     (if has-attrs? (next more) more)]
    (into [tag (merge existing attrs)] children)))

(defn with-render-version
  "`html`, a single rooted element, with `data-hyper-render-version` set to
   `version` on its root."
  [version html]
  (str/replace-first html #"^<([A-Za-z][A-Za-z0-9-]*)"
                     (str "<$1 data-hyper-render-version=\"" version "\"")))

(defn- check-region-unique!
  "Throw when `id` was already registered by an earlier region in this render.
   Positional ids are unique by construction, so a clash always means two
   regions resolved to the same `:key`/`:id`."
  [tab-id id]
  (when-let [acc context/*registered-subview-ids*]
    (when (contains? @acc id)
      (throw (ex-info (str "Duplicate region id " (pr-str id)
                           " in one render — :key/:id values must be unique.")
                      {:hyper/region-id id :hyper/tab-id tab-id})))))

;; ---------------------------------------------------------------------------
;; Registration
;; ---------------------------------------------------------------------------

(declare wire-subview!)

(defn- dep-key
  "What decides `dep`'s watch: the atom and path for a cursor, which is
   created anew each render, and `dep` itself otherwise."
  [dep]
  (if (instance? Cursor dep)
    [::cursor (.-parent-atom ^Cursor dep) (.-full-path ^Cursor dep)]
    dep))

(defn- same-deps?
  "True when dep collections `xs` and `ys` watch the same things, in any order."
  [xs ys]
  (or (identical? xs ys)
      ;; Usually the same deps in the same order, often the same objects.
      (and (= (count xs) (count ys))
           (if (and (vector? xs) (vector? ys))
             (let [n (count xs)]
               (loop [i 0]
                 (or (= i n)
                     (let [x (nth xs i) y (nth ys i)]
                       (and (or (identical? x y) (= (dep-key x) (dep-key y)))
                            (recur (inc i)))))))
             (every? true? (map #(= (dep-key %1) (dep-key %2)) xs ys))))
      (= (set (map dep-key xs)) (set (map dep-key ys)))))

(declare teardown-subview-watches!)

(defn- rewire-subview!
  "Replace subview `sid`'s dep watches with watches on its current deps."
  [app-state* tab-id sid]
  (let [deps     (:deps (get-subview app-state* tab-id sid))
        new-keys (set (map dep-key deps))
        kept     (filter (comp new-keys dep-key)
                         (vals (get-in @app-state* [:tabs tab-id :subview-watches sid])))]
    ;; Hold the deps that stay watched so releasing the old watches does not
    ;; dispose them.
    (doseq [dep kept] (watch/retain-source! app-state* dep))
    (teardown-subview-watches! app-state* tab-id sid)
    (wire-subview! app-state* tab-id sid)
    (doseq [dep kept] (watch/release-source! app-state* dep))))

(defn register-subview!
  "Record/refresh a subview during a render, marking it live for this render
   cycle so it survives the post-render sweep, and wire its dep watches when a
   renderer is present (see `wire-subview!`).  A subview registered again with
   different deps watches its new deps instead of its old ones.  Wiring can
   enqueue a partial render if a dep already changed.  Idempotent.

   `spec` keys (all optional unless noted):
   - :deps        vector of Watchable sources to subscribe (ref-counted)
   - :on-change   :partial (default) | :full — what a dep change triggers
   - :scope       :render (default) | :mount — sweep lifetime (see below)
   - :render-fn   thunk returning hiccup (render-bearing subviews)
   - :html-id     the element id targeted by partial fragments
   - :dep-vals    snapshot of (mapv peek-dep deps) at last render
   - :action-idx  the render's position counter when the body started, so a
                  partial render numbers what it draws as a full render does
   - :nested-ids  ids of the subviews registered by the body's last render
   - :mount       (fn [] -> resource) run once when the subview first appears
   - :unmount     (fn [resource] ...) run when the subview is swept/torn down
   - :resource    value returned by :mount, threaded into :unmount

   `:scope` decides the sweep lifetime: `:render` subviews (reactive regions)
   are re-registered every full render and swept when absent from it, or from
   a partial render of the region they were drawn in; `:mount` subviews
   (h/watch!, async workers — registered once in form-2 setup / a form-3
   :mount) survive both sweeps and are torn down only on page-view remount
   (navigation) or tab disconnect.

   Returns the stored spec."
  [app-state* tab-id sid spec]
  (context/note-registered! sid)
  (let [spec (cond-> spec
               (nil? (:on-change spec)) (assoc :on-change :partial)
               (nil? (:scope spec))     (assoc :scope :render))]
    (if (and context/*pending-subviews* (= :render (:scope spec)))
      (swap! context/*pending-subviews* assoc sid spec)
      (do
        (swap! app-state* assoc-in [:tabs tab-id :subviews sid] spec)
        (wire-subview! app-state* tab-id sid)))
    spec))

;; ---------------------------------------------------------------------------
;; Realizing region bodies
;; ---------------------------------------------------------------------------
;; Evaluate the parts of a hiccup tree that Chassis would otherwise evaluate
;; while writing HTML.
;;
;; Chassis treats lazy seqs, fns, derefs, eductions, alias elements and
;; custom `Node` types as branches it expands while serializing, and fn and
;; deref attribute values as values it computes while writing the opening tag.
;; A region body is written long after the region's bindings are gone (at the
;; page write, or at the enclosing partial render), so hyper calls in those
;; nodes (`h/action`, `h/reactive`, cursor reads) would run outside the region
;; they appear in.
;;
;; `realize` walks a tree depth first in Chassis's order and evaluates every
;; such node now, returning hiccup that Chassis writes to the same HTML
;; without evaluating anything.  It decides what to evaluate by asking Chassis's
;; own protocols, so it follows Chassis's rules and any extensions to them
;; (plain strings, numbers, keywords, booleans and chars are skipped first):
;;
;; - children: anything `c/branch?` other than a vector is replaced by a seq
;;   of its realized `c/children`; alias elements are expanded with
;;   `c/resolve-alias-element`;
;; - attribute values: a value whose `AttributeValue` is Chassis's default
;;   and whose `AttributeValueFragment` is Chassis's `IDeref` or `Fn`
;;   implementation is evaluated; collections and maps are walked.  Values
;;   with their own implementation (hyper's signals, `RawExpr`) are left
;;   alone, since they render themselves when written.
;;
;; Subtrees that are unchanged keep their identity.  A subtree whose metadata
;; has `::realized` is returned as is, so a region's result is not walked
;; again by the regions around it.  A vector built from such a result
;; (`conj`, `assoc`) is walked, so what was added to it is evaluated.

(deftype ^:private Evaluated [v]
  clojure.lang.IDeref
  (deref [_] v))

(defn- chassis-impl
  "Chassis's implementation of `protocol` for `class`."
  [protocol class]
  (get-in protocol [:impls class]))

(defn- classify
  "How Chassis writes a value like `x`: `[default-writer? fragment-kind]`.
   `default-writer?` is true when its `AttributeValue` is Chassis's default,
   so it is written through `attribute-value-fragment`; `fragment-kind` is
   :deref, :fn, :coll or :map for Chassis's own implementations of those, and
   :other otherwise (including types that write themselves, like signals)."
  [x]
  (let [f (find-protocol-impl c/AttributeValueFragment x)]
    [(identical? (find-protocol-impl c/AttributeValue x) (chassis-impl c/AttributeValue Object))
     (condp identical? f
       (chassis-impl c/AttributeValueFragment clojure.lang.IDeref)   :deref
       (chassis-impl c/AttributeValueFragment clojure.lang.Fn)       :fn
       (chassis-impl c/AttributeValueFragment java.util.Collection)  :coll
       (chassis-impl c/AttributeValueFragment java.util.Map)         :map
       :other)]))

;; `find-protocol-impl` walks the class hierarchy on every call, so the answer
;; is cached per class.  The cache belongs to the protocols' current
;; implementations, and starts over when either is extended.
(defonce ^:private class-cache (atom {:av nil :avf nil :classes {}}))

(defn- class-info
  [x]
  (let [av    (:impls c/AttributeValue)
        avf   (:impls c/AttributeValueFragment)
        cache @class-cache
        cls   (class x)]
    (or (when (and (identical? av (:av cache)) (identical? avf (:avf cache)))
          (get (:classes cache) cls))
        (let [info (classify x)]
          (swap! class-cache (fn [cache]
                               (if (and (identical? av (:av cache)) (identical? avf (:avf cache)))
                                 (assoc-in cache [:classes cls] info)
                                 {:av av :avf avf :classes {cls info}})))
          info))))

(declare realize-fragment)

(defn- plain?
  "True for values Chassis writes as they are, without evaluating anything.
   Checked before any protocol lookup, since most nodes and attribute values
   are plain."
  [x]
  (or (nil? x) (string? x) (number? x) (keyword? x) (boolean? x) (char? x)))

(defn- realize-each
  "Apply `f` to each item of `xs` in order.  Returns the vector of results, or
   nil when every result is identical to its item (allocating nothing)."
  [f ^Iterable xs]
  (let [it (.iterator xs)]
    (loop [i 0 acc nil]
      (if (.hasNext it)
        (let [x (.next it)
              y (f x)]
          (cond
            acc              (recur (inc i) (conj! acc y))
            (identical? x y) (recur (inc i) nil)
            :else            (recur (inc i) (conj! (reduce conj! (transient []) (take i xs)) y))))
        (some-> acc persistent!)))))

(defn- realize-fragment-map
  "Realize the values of a style-map attribute value that Chassis writes."
  [m]
  (reduce-kv (fn [acc k v]
               (if (c/attribute-key? k)
                 (let [v' (realize-fragment v)]
                   (if (identical? v v') acc (assoc acc k v')))
                 acc))
             m
             m))

(defn- realize-fragment
  "Realize a value that Chassis writes with `attribute-value-fragment`."
  [v]
  (if (or (plain? v) (instance? Evaluated v))
    v
    (case (second (class-info v))
      :deref (Evaluated. (.deref ^clojure.lang.IDeref v))
      :fn    (Evaluated. (v))
      :coll  (or (realize-each realize-fragment v) v)
      :map   (if (map? v) (realize-fragment-map v) v)
      v)))

(defn- realize-attr
  "Realize an attribute value.  Values with their own `AttributeValue`
   implementation (booleans, nil, `RawExpr`) write themselves and are left
   alone."
  [v]
  (if (and (not (plain? v)) (first (class-info v)))
    (realize-fragment v)
    v))

(defn- realize-attrs
  "Realize the values of an element's attribute map that Chassis writes."
  [attrs]
  (if (map? attrs)
    (reduce-kv (fn [acc k v]
                 (if (and (some? v) (c/attribute-key? k))
                   (let [v' (realize-attr v)]
                     (if (identical? v v') acc (assoc acc k v')))
                   acc))
               attrs
               attrs)
    attrs))

(defn- marked?
  "True when `node` is the very vector `mark-realized` returned.  A vector
   built from it (`conj`, `assoc`) carries the same metadata but is walked."
  [node]
  (when-let [^objects holder (::realized (meta node))]
    (identical? node (aget holder 0))))

(defn- marked-or-plain?
  [node]
  (or (plain? node) (marked? node)))

(defn- all-done?
  "True when every item of `xs` from index `start` is plain or marked, so
   realizing them would return each as is."
  [xs ^long start]
  (if (vector? xs)
    (let [n (count xs)]
      (loop [i start]
        (cond
          (>= i n)                         true
          (marked-or-plain? (nth xs i))    (recur (inc i))
          :else                            false)))
    (let [it (.iterator ^Iterable xs)]
      (loop []
        (cond
          (not (.hasNext it))              true
          (marked-or-plain? (.next it))    (recur)
          :else                            false)))))

;; `realize` walks the tree with an explicit stack of frames, like Chassis's
;; own `reduce-tree`, so tree depth is bounded by `c/stack-max-depth` rather
;; than by the JVM thread stack.  A frame holds a node whose children are
;; being realized.

(definterface ^:private IRealizeFrame
  (nextChild [])
  (record [y])
  (finish [])
  (^long depth []))

(def ^:private no-more-children (Object.))

(deftype ^:private RealizeFrame
         [kind                 ; :element, :vector, :seq or :branch
          node                 ; the node being realized
          items                ; its children (a vector, seq or Iterable)
          ^java.util.Iterator iter
          ^long node-depth
          attrs                ; :element — its realized attribute map
          ^:unsynchronized-mutable acc   ; transient results, nil while all identical
          ^:unsynchronized-mutable ^long idx ; index of `cur` in `items`
          ^:unsynchronized-mutable cur]  ; the child being realized
  IRealizeFrame
  (nextChild [_]
    (if (.hasNext iter)
      (let [child (.next iter)]
        (set! cur child)
        (set! idx (inc idx))
        child)
      no-more-children))
  (record [_ y]
    (cond
      acc              (set! acc (conj! acc y))
      (identical? cur y) nil
      :else            (set! acc (conj! (reduce conj! (transient []) (take idx items)) y)))
    nil)
  (finish [_]
    (let [acc (some-> acc persistent!)]
      (case kind
        :element (let [attrs? (c/has-attrs? node)]
                   (if (and (nil? acc) (or (not attrs?) (identical? attrs (nth node 1))))
                     node
                     (with-meta (into (cond-> [(nth node 0)] attrs? (conj attrs))
                                      (or acc items))
                       (meta node))))
        :vector  (if acc (with-meta acc (meta node)) node)
        :seq     (if acc (seq acc) node)
        :branch  (seq acc))))
  (depth [_] node-depth))

(defn- frame
  ^RealizeFrame [kind node items depth attrs]
  ;; A :branch is always rebuilt, so its results are collected from the start.
  (RealizeFrame. kind node items (.iterator ^Iterable items) (long depth) attrs
                 (when (identical? kind :branch) (transient []))
                 -1
                 nil))

(declare render-view! add-view-watch!)

(defn- view-head
  "The fn heading `v` when `v` is a view (`[view-fn & args]`) or a plain-fn
   call (`[defc-fn & args]`), rendered during a hyper render; else nil.  A
   Var head is dereferenced."
  [v]
  (when (and context/*request* (pos? (count v)))
    (let [h (nth v 0)
          f (if (var? h) @h h)]
      (when (fn? f) f))))

(defn realize
  "Return `node` with every node and attribute value Chassis would evaluate
   while writing it evaluated now, in Chassis's order.  See the section
   comment above.

   During a hyper render, a vector headed by a fn is a view
   (`render-view!`), except for fns marked with `context/mark-plain-fn!`,
   which are called with the rest of the vector.  Outside one, it is a
   Chassis fragment as before."
  [node]
  (let [stack (java.util.ArrayDeque.)]
    ;; `x` is a node to enter at `depth` when `enter?`, otherwise the realized
    ;; form of the top frame's current child (or of the root, when the stack
    ;; is empty).  Nodes whose children need nothing are returned without a
    ;; frame.
    (loop [enter? true x node depth 0]
      (if enter?
        (do
          (when (> depth c/stack-max-depth)
            (throw (IllegalArgumentException. "Stack max depth exceeded.")))
          (cond
            (marked-or-plain? x)
            (recur false x 0)

            (vector? x)
            (if (c/element-vector? x)
              (if (c/alias-element? x)
                (recur true (c/resolve-alias-element x) (inc depth))
                (let [attrs? (c/has-attrs? x)
                      start  (if attrs? 2 1)
                      attrs  (when attrs? (nth x 1))
                      attrs' (realize-attrs attrs)]
                  (if (and (identical? attrs attrs') (all-done? x start))
                    (recur false x 0)
                    (do (.push stack (frame :element x (subvec x start) depth attrs'))
                        (recur false stack 0)))))
              (if-let [f (view-head x)]
                (if (context/plain-fn? f)
                  (recur true (apply f (subvec x 1)) (inc depth))
                  (recur false (render-view! x f) 0))
                (if (all-done? x 0)
                  (recur false x 0)
                  (do (.push stack (frame :vector x x depth nil))
                      (recur false stack 0)))))

            (seq? x)
            (if (all-done? x 0)
              (recur false x 0)
              (do (.push stack (frame :seq x x depth nil))
                  (recur false stack 0)))

            (c/branch? x)
            (do (.push stack (frame :branch x (c/children x) depth nil))
                (recur false stack 0))

            :else
            (recur false x 0)))
        ;; `stack` itself as `x` means a frame was just pushed: start on its
        ;; first child rather than recording a result.
        (if-let [^RealizeFrame f (.peek stack)]
          (do (when-not (identical? x stack) (.record f x))
              (let [child (.nextChild f)]
                (if (identical? child no-more-children)
                  (do (.pop stack)
                      (recur false (.finish f) 0))
                  (recur true child (inc (.depth f))))))
          x)))))

(defn mark-realized
  "Mark the vector `hiccup` as realized, so `realize` returns it as is.  Only
   the returned vector is marked: one built from it is walked again, which
   evaluates only what was added."
  [hiccup]
  (let [holder (object-array 1)
        marked (with-meta hiccup (assoc (meta hiccup) ::realized holder))]
    (aset holder 0 marked)
    marked))

(defn- run-region-body
  "Run a region's `render-fn` in a region of its own during a render (see
   `context/child-region`; `opts` is its), at `path` with its views scoped by
   `view-scope`, and realize its body there (see `realize`), so lazy seqs,
   fns and derefs in it run inside the region.  Returns
   `[body action-idx nested-ids dep-paths]`: the body, the render's position
   counter before it ran, the ids of the subviews it registered, and the
   cursor paths it covered when it finished."
  ([path view-scope render-fn]
   (run-region-body path view-scope render-fn nil))
  ([path view-scope render-fn opts]
   (let [parent     context/*region*
         region     (context/child-region parent path view-scope opts)
         action-idx (some-> context/*action-idx* deref)
         body       (binding [context/*region* region]
                      (realize (render-fn)))
         registered @(:registered region)]
     (some-> parent :registered (swap! into registered))
     [body action-idx (when context/*registered-subview-ids* registered) @(:dep-paths region)])))

(defn- cursor-dep-path-xf
  "Transducer: the full paths of the `app-state*`-backed Cursors among deps."
  [app-state*]
  (keep (fn [d]
          (when (and (instance? hyper.state.Cursor d)
                     (identical? (.-parent-atom ^hyper.state.Cursor d) app-state*))
            (.-full-path ^hyper.state.Cursor d)))))

(defn- reactive-view
  "The view behind h/reactive: watches `deps` and calls `render-fn`."
  [deps render-fn]
  (doseq [dep deps] (add-view-watch! dep))
  (render-fn))

(defn render-reactive!
  "Render an h/reactive region inline during a render: a form-1 view (see
   `render-view!`) that watches `deps` and calls `render-fn`.

   Always re-executes `render-fn` because the body may close over parent data
   (cursor values, fn args, watched snapshots) that changed but is not tracked
   in `deps`.  Returns the realized hiccup, marked so enclosing regions do not
   walk it again.  The page or an enclosing partial render writes it to HTML
   once.

   The instance id is `key`, scoped by the region path, or else
   `fallback-id` (the positional id).  The region's element id is the root
   element's own `:id`, or else the instance id.  A `key` also scopes the
   region path for nested regions.  A dep change re-renders only this
   region."
  [app-state* tab-id key fallback-id deps render-fn]
  (let [token (when (some? key) (key->token key))]
    (render-view! [reactive-view deps render-fn] reactive-view
                  {:tab-id      tab-id
                   :app-state*  app-state*
                   :instance-id (if token (scoped-id "r_" tab-id token) fallback-id)
                   :path        (cond-> (context/region-path) token (conj token))
                   :form-1?     true
                   :plain-args? true})))

;; ---------------------------------------------------------------------------
;; Partial render (called from the renderer thread for targeted updates)
;; ---------------------------------------------------------------------------

(declare remove-subview! unmount-orphan-views!)

(defn- drawn-under
  "Ids of the subviews in `subviews` drawn by subview `sid`'s body, at any
   depth."
  [subviews sid]
  (loop [todo (vec (get-in subviews [sid :nested-ids]))
         seen #{}]
    (if-let [id (peek todo)]
      (if (or (seen id) (= id sid))
        (recur (pop todo) seen)
        (recur (into (pop todo) (get-in subviews [id :nested-ids])) (conj seen id)))
      seen)))

(defn dedup-dirty-ids
  "Remove any region id from `dirty-ids` that is nested under another region
   in `dirty-ids`, since re-rendering the outer region already re-renders it."
  [app-state* tab-id dirty-ids]
  (if (<= (count dirty-ids) 1)
    dirty-ids
    (let [subviews (get-in @app-state* [:tabs tab-id :subviews])
          covered  (reduce (fn [acc sid]
                             (into acc (drawn-under subviews sid)))
                           #{}
                           dirty-ids)]
      (remove covered dirty-ids))))

(defn- region-spec
  "The spec of the region `sid` names: a subview, or the region of view
   instance `sid`, whose watches enqueue it before its region is
   registered."
  [app-state* tab-id sid]
  (or (get-subview app-state* tab-id sid)
      (some->> (get-in @app-state* [:tabs tab-id :views sid :html-id])
               (get-subview app-state* tab-id))))

(defn- render-region
  "Render region `sid` from its `spec` in a partial render's context.
   Returns `{:html :drawn :new-deps :dep-vals :page-paths :page-vals}`: its
   HTML, the subviews it drew, its deps now, the values its old deps had
   before it rendered, and the cursor paths it read outside any region, with
   the value each first read returned."
  [app-state* tab-id sid {:keys [render-fn deps] :as spec}]
  (when-let [idx (:action-idx spec)]
    (reset! context/*action-idx* idx))
  (binding [context/*region* (context/child-region context/*region*
                                                   (:region-path spec [])
                                                   (:view-scope spec sid)
                                                   {:dep-paths (:region-dep-paths spec #{})})]
    (let [;; What the body reads, as render-reactive! records it.
          dep-vals   (mapv peek-dep deps)
          body       (realize (render-fn))
          drawn      @context/*registered-subview-ids*
          [_ hiccup] (resolve-region-id sid sid drawn body)
          sig-attrs  (signal/format-signal-attrs @context/*declared-signals*)]
      {:html       (c/html (cond-> hiccup sig-attrs (merge-root-attrs sig-attrs)))
       :drawn      drawn
       ;; A form-1 view's body may have watched other sources.
       :new-deps   (get-in @app-state* [:tabs tab-id :views (:instance-id spec) :deps] deps)
       :dep-vals   dep-vals
       :page-paths @context/*page-cursor-paths*
       :page-vals  @context/*page-cursor-values*})))

(defn- commit-region-render!
  "Store region `sid`'s render (see `render-region`) in its `spec`, add the
   cursor paths it read outside any region to the page's, catching up any
   that changed since, and watch its new deps if they changed."
  [app-state* tab-id sid {:keys [deps] :as spec}
   {:keys [drawn new-deps dep-vals page-paths page-vals]}]
  (let [same? (same-deps? deps new-deps)]
    ;; Reads here are live, so compare with what each first read saw.
    (watch/catch-up-page-paths!
      tab-id
      page-vals
      (swap-vals! app-state*
                  (fn [state]
                    (cond-> (assoc-in state [:tabs tab-id :subviews sid]
                                      (assoc spec
                                             :deps       new-deps
                                             :dep-vals   (when same? dep-vals)
                                             :html-id    sid
                                             :nested-ids drawn))
                      (and (seq page-paths)
                           (some? (get-in state [:tabs tab-id :page-cursor-paths])))
                      (update-in [:tabs tab-id :page-cursor-paths] into page-paths))))
      page-paths)
    (when-not same?
      (wire-subview! app-state* tab-id sid))))

(defn- sweep-undrawn!
  "Remove the render-scoped subviews in `under` (what a region drew before)
   that are not in `drawn` (what it drew now), and the view instances no
   region refers to any more."
  [app-state* tab-id under drawn]
  (doseq [id    (clojure.set/difference under drawn)
          :when (= :render (:scope (get-subview app-state* tab-id id)))]
    (remove-subview! app-state* tab-id id))
  (unmount-orphan-views! app-state* tab-id))

(defn partial-render
  "Re-render a single render-bearing subview and return the HTML string for a
   targeted Datastar fragment.  Updates the spec, and removes the
   render-scoped subviews its previous render drew that this one did not (see
   `sweep-stale!`).  Returns nil when the subview is no longer registered or
   has no render-fn, or when it is a view that renders the page instead (see
   `render-view!`).  `sid` may name a view instance; its region is rendered."
  [app-state* tab-id sid]
  (when-let [spec (region-spec app-state* tab-id sid)]
    (cond
      (:escalate? spec)
      (when-let [trigger-render! (get-in @app-state* [:tabs tab-id :renderer :trigger-render!])]
        (trigger-render!)
        nil)

      (:render-fn spec)
      (let [sid       (:html-id spec sid)
            tab-state (get-in @app-state* [:tabs tab-id])
            req       (context/context-request app-state* tab-id (:session-id tab-state))
            under     (drawn-under (:subviews tab-state) sid)]
        (with-bindings* (context/partial-render-bindings req)
          (fn []
            (let [{:keys [html drawn] :as result} (render-region app-state* tab-id sid spec)
                  version                         (actions/record-render! app-state* tab-id
                                                                          {:region  sid
                                                                           :html    html
                                                                           :actions @context/*rendered-actions*})]
              (commit-region-render! app-state* tab-id sid spec result)
              (sweep-undrawn! app-state* tab-id under drawn)
              ;; Action ids repeat across renders, so a click in the region
              ;; names this render's version rather than the page's.
              (cond->> html
                version (with-render-version version)))))))))

;; ---------------------------------------------------------------------------
;; Dep watches (reference-counted)
;; ---------------------------------------------------------------------------

(defn setup-subview-watches!
  "Set up watches on a subview's deps.  When any dep changes, the callback
   fires according to `on-change`: `:full` invokes `trigger-render!` (a full
   page re-render), anything else (`:partial`) invokes `(enqueue-partial! sid)`.
   Uses reference counting via retain/release on each dep."
  [app-state* tab-id sid deps on-change trigger-render! enqueue-partial!]
  ;; A dep listed twice gets one watch, so it is retained once per release.
  (doseq [[watch-key dep] (into {}
                                (map (fn [dep] [(keyword (str "subview-" sid "-" (System/identityHashCode dep))) dep]))
                                deps)]
    (watch/retain-source! app-state* dep)
    (proto/-add-watch dep watch-key
                      (fn [_old _new]
                        (if (= on-change :full)
                          (when trigger-render! (trigger-render!))
                          (when enqueue-partial! (enqueue-partial! sid)))))
    (swap! app-state* update-in [:tabs tab-id :subview-watches sid]
           (fnil assoc {}) watch-key dep)))

(defn teardown-subview-watches!
  "Remove watches and release dep refcounts for a subview."
  [app-state* tab-id sid]
  (let [watches (get-in @app-state* [:tabs tab-id :subview-watches sid])]
    (doseq [[watch-key dep] watches]
      (proto/-remove-watch dep watch-key)
      (watch/release-source! app-state* dep))
    (swap! app-state* update-in [:tabs tab-id :subview-watches] dissoc sid)))

(defn setup-new-watches!
  "Set up dep watches for subviews that don't already have them.  Called after
   each full render to wire up new/changed subviews.

   `trigger-render!` is a zero-arg fn (full re-render) for `:full` subviews;
   `enqueue-partial!` is a one-arg fn (component-id) for `:partial` subviews.
   Either may be nil when that change policy is not in use."
  [app-state* tab-id trigger-render! enqueue-partial!]
  (let [subviews    (get-in @app-state* [:tabs tab-id :subviews])
        watched-ids (set (keys (get-in @app-state* [:tabs tab-id :subview-watches])))]
    (doseq [[sid {:keys [deps on-change]}] subviews
            :when                          (and (seq deps)
                                                (not (contains? watched-ids sid)))]
      (setup-subview-watches! app-state* tab-id sid deps (or on-change :partial)
                              trigger-render! enqueue-partial!))))

;; ---------------------------------------------------------------------------
;; Sweep / teardown
;; ---------------------------------------------------------------------------

(defn- run-unmount!
  "Run a subview's :unmount on its :resource (if any).  The seam for
   resource-owning subviews (form-3 regions, async workers)."
  [spec]
  (when-let [u (:unmount spec)]
    (u (:resource spec))))

(declare unmount-view!)

(defn- remove-subview!
  "Tear down subview `sid`'s watches, run its :unmount and drop it."
  [app-state* tab-id sid]
  (teardown-subview-watches! app-state* tab-id sid)
  (run-unmount! (get-subview app-state* tab-id sid))
  (swap! app-state* update-in [:tabs tab-id :subviews] dissoc sid))

(defn- unmount-orphan-views!
  "Unmount the view instances no region refers to: those no longer drawn,
   including any whose region was never committed because its render
   failed."
  [app-state* tab-id]
  (let [{:keys [views subviews]} (get-in @app-state* [:tabs tab-id])
        orphans                  (into []
                                       (keep (fn [[sid {:keys [html-id]}]]
                                               (when-not (= sid (:instance-id (get subviews html-id)))
                                                 sid)))
                                       views)]
    (doseq [sid orphans]
      (unmount-view! app-state* tab-id sid))))

(defn sweep-stale!
  "Remove *render-scoped* subviews that were not re-registered during the last
   full render: tear down their watches, release dep refcounts, and run any
   :unmount.  Mount-scoped subviews (h/watch!, async) are immune — they are
   torn down by `teardown-mount-scoped!` (on remount) or `teardown-all!` (on
   disconnect).  Then unmounts the view instances no region refers to (see
   `unmount-orphan-views!`)."
  [app-state* tab-id live-ids]
  (let [stale (into []
                    (keep (fn [[sid sv]]
                            (when (and (= :render (:scope sv))
                                       (not (contains? live-ids sid)))
                              sid)))
                    (get-in @app-state* [:tabs tab-id :subviews]))]
    (doseq [sid stale]
      (remove-subview! app-state* tab-id sid))
    (unmount-orphan-views! app-state* tab-id)))

(defn teardown-mount-scoped!
  "Tear down *mount-scoped* subviews for a tab (h/watch!, background workers).
   When `owner` is given, only subviews belonging to that mount owner
   (`:page` or a middleware slot) are torn down; otherwise all mount-scoped
   subviews are torn down."
  ([app-state* tab-id]
   (teardown-mount-scoped! app-state* tab-id nil))
  ([app-state* tab-id owner]
   (doseq [[sid sv] (get-in @app-state* [:tabs tab-id :subviews])
           :when    (and (= :mount (:scope sv))
                         (or (nil? owner)
                             (= owner (:owner sv :page))))]
     (teardown-subview-watches! app-state* tab-id sid)
     (run-unmount! sv)
     (swap! app-state* update-in [:tabs tab-id :subviews] dissoc sid))))

(defn teardown-all!
  "Remove all subviews and view instances for a tab.  Called on disconnect."
  [app-state* tab-id]
  (doseq [sid (keys (get-in @app-state* [:tabs tab-id :views]))]
    (unmount-view! app-state* tab-id sid))
  (doseq [sid (keys (get-in @app-state* [:tabs tab-id :subviews]))]
    (teardown-subview-watches! app-state* tab-id sid)
    (run-unmount! (get-subview app-state* tab-id sid)))
  (swap! app-state* update-in [:tabs tab-id] dissoc :subviews :views))

;; ---------------------------------------------------------------------------
;; Views
;; ---------------------------------------------------------------------------
;;
;; A view is a fn heading a hiccup vector: `[item-view {:key id :item item}]`.
;; Each instance is a region (re-rendered alone when one of its deps changes)
;; with the page's form-1/2/3 lifecycle:
;;
;; - form-1: `(fn [& args] -> hiccup)`, called every render;
;; - form-2: `(fn [& args] -> (fn [& args] -> hiccup))`; the outer call is
;;   setup, run once per instance;
;; - form-3: `(fn [& args] -> (h/view {:mount :render :unmount}))`, with
;;   `:render` called as `(render resource & args)`.
;;
;; The render fn gets the vector's current args on every render.  A source
;; passed to h/watch! in setup (or in a form-1 body) becomes a dep of the
;; view; in setup, its watch is attached before the view first renders.
;; Workers spawned with h/spawn! in a view are owned by it.
;;
;; Identity: the enclosing scope (page, region or view) plus the `:key` of the
;; props map (the first arg, when a map) and the view fn's name, or plus the
;; view's position among the scope's unkeyed views.  This is the instance id.
;; An instance is reused while its id, its view fn and the tab's :mount-epoch
;; (advanced when a page or middleware remounts) are unchanged; otherwise it
;; remounts.
;;
;; Its region is registered under its element id: the root element's own
;; :id, or else the instance id (see `resolve-region-id`), with :instance-id
;; naming the instance.  Instances live at [:tabs id :views instance-id],
;; written when they mount.  One that no region refers to is unmounted (see
;; `unmount-orphan-views!`): its watches are removed (sources disposed when
;; unwatched), form-3 :unmount runs, and what it owns is torn down.
;;
;; h/reactive is a form-1 view that watches its deps and calls its body,
;; with an instance id of its own (see `render-reactive!`).

(defn- view-owner [sid] [:view sid])

(defn- view-id
  [tab-id f props]
  (let [region context/*region*
        scope  (format "%08x" (bit-and (hash (str (:scope region "page"))) 0xffffffff))
        k      (when (map? props) (:key props))
        token  (if (some? k)
                 (str "k" (key->token k) "_"
                      (format "%08x" (bit-and (hash (.getName (class f))) 0xffffffff)))
                 (str "p" (if-let [c (:counter region)] (swap! c inc) 0)))]
    (str "v_" tab-id "_" scope "_" token)))

;; What a view's setup or render passes to h/watch!: the sources, in order,
;; and, for a render, the value each had when watched.  The :watches of the
;; view's region (see `context/*region*`); used by one thread.
(deftype ViewCollector [^java.util.ArrayList watches ^java.util.HashMap vals app-state])

(defn- view-collector
  "A collector for a render, or, with `vals?` false, for setup, whose
   sources are watched before the view renders."
  ([app-state*] (view-collector app-state* true))
  ([app-state* vals?]
   (ViewCollector. (java.util.ArrayList.) (when vals? (java.util.HashMap.)) app-state*)))

(defn add-view-watch!
  "h/watch! in a view: make `source` a dep of the view being rendered.  A
   cursor's path is covered by the view from here on, so reading it does not
   make the page depend on it.  In a render, records the source's value now,
   before the body reads it."
  [source]
  (let [region           context/*region*
        ^ViewCollector c (:watches region)]
    (.add ^java.util.ArrayList (.-watches c) source)
    (when (and (instance? Cursor source)
               (identical? (.-parent-atom ^Cursor source) (.-app-state c)))
      (let [path      (.-full-path ^Cursor source)
            dep-paths (:dep-paths region)]
        (when-not (contains? @dep-paths path)
          (vswap! dep-paths conj path))))
    (when-let [^java.util.HashMap vals (.-vals c)]
      (when-not (.containsKey vals source)
        (.put vals source (peek-dep source)))))
  nil)

(defn- unmount-view!
  "Unmount view instance `sid`: remove the watches attached when it mounted,
   run its form-3 :unmount, tear down what it owns, and drop it.  Its
   region's watches go with the region."
  [app-state* tab-id sid]
  (when-let [entry (get-in @app-state* [:tabs tab-id :views sid])]
    (swap! app-state* update-in [:tabs tab-id :views] dissoc sid)
    (teardown-subview-watches! app-state* tab-id sid)
    (forms/run-unmount! entry)
    (teardown-mount-scoped! app-state* tab-id (view-owner sid))))

(defn- attach-view-watches!
  "Watch a newly mounted view's deps now, before it first renders, when a
   renderer is attached.  Without one (an HTTP render) they are wired when
   the event stream connects.  The watches are kept under the instance id
   until its region is wired (see `wire-subview!`); a change enqueues the
   instance id, which `partial-render` resolves to its region."
  [app-state* tab-id sid deps]
  (when (seq deps)
    (when-let [{:keys [trigger-render! trigger-partial!]}
               (get-in @app-state* [:tabs tab-id :renderer])]
      (setup-subview-watches! app-state* tab-id sid deps :partial
                              trigger-render! trigger-partial!))))

(defn- render-call
  "A thunk calling instance `entry`'s render with `args`: its render fn for
   form-2/3, the view fn `f` for form-1."
  [entry f args]
  (if (= :form-1 (:form entry))
    #(apply f args)
    #(context/with-active-guard (fn [] (apply (:render-fn entry) args)))))

(defn- mount-view!
  "Mount instance `sid` of view `f`: call it with `args` (as form-1 with
   `form-1?`, else resolving its form, see `forms/resolve-form`), store the
   instance, and return a thunk for its first render.  Sources setup passes
   to h/watch! are its deps for the instance's life, watched now; a form-1
   view's call was its render, so they go to `collector`."
  [app-state* tab-id sid f args ^ViewCollector collector form-1?]
  (let [setup      (view-collector app-state* form-1?)
        resolved   (binding [context/*region* (context/region-with context/*region* {:watches setup})]
                     (if form-1?
                       {:form :form-1 :body (apply f args)}
                       (forms/resolve-form #(apply f args))))
        form-1     (= :form-1 (:form resolved))
        setup-deps (if form-1 [] (vec (distinct (.-watches ^ViewCollector setup))))]
    (when form-1
      (.addAll ^java.util.ArrayList (.-watches collector)
               ^java.util.ArrayList (.-watches ^ViewCollector setup))
      (when-let [vals (.-vals ^ViewCollector setup)]
        (.putAll ^java.util.HashMap (.-vals collector) vals)))
    (swap! app-state* assoc-in [:tabs tab-id :views sid]
           (assoc (dissoc resolved :body)
                  :source-fn  f
                  :epoch      (get-in @app-state* [:tabs tab-id :mount-epoch] 0)
                  :setup-deps setup-deps
                  :deps       setup-deps))
    (if form-1
      (constantly (:body resolved))
      (do (attach-view-watches! app-state* tab-id sid setup-deps)
          (render-call resolved f args)))))

(defn- update-view-deps!
  "Make instance `sid`'s deps setup's plus what `collector` collected.
   Returns `[entry dep-vals]`: the instance, and the values its deps had
   when watched, when all of them were."
  [app-state* tab-id sid ^ViewCollector collector]
  (let [{:keys [setup-deps deps] :as entry} (-> @app-state* (get :tabs) (get tab-id) (get :views) (get sid))
        ^java.util.ArrayList watched        (.-watches collector)
        new-deps                            (if (and (empty? setup-deps) (<= (.size watched) 1))
                                              (vec watched)
                                              (vec (distinct (concat setup-deps watched))))
        ^java.util.HashMap vals             (.-vals collector)]
    [(if (and entry (not (same-deps? deps new-deps)))
       (-> (swap! app-state* update-in [:tabs tab-id :views sid]
                  #(some-> % (assoc :deps new-deps)))
           (get :tabs) (get tab-id) (get :views) (get sid))
       entry)
     (when (every? #(.containsKey vals %) new-deps)
       (mapv #(.get vals %) new-deps))]))

(defn- partial-render-fn
  "The :render-fn of instance `sid`'s region, for its partial renders:
   renders it with `args` as its own view, and returns the realized body."
  [app-state* tab-id sid f args]
  (fn []
    (when-let [entry (get-in @app-state* [:tabs tab-id :views sid])]
      (forms/skip-setup-actions! entry)
      (let [collector (view-collector app-state*)
            body      (binding [context/*region* (context/region-with context/*region*
                                                                      {:owner   (view-owner sid)
                                                                       :watches collector})]
                        (realize ((render-call entry f args))))]
        (update-view-deps! app-state* tab-id sid collector)
        (cond-> body (vector? body) mark-realized)))))

(defn- drawn-content?
  "True when `x`, a view's args, holds hiccup an enclosing region already
   drew (`h/reactive`, `h/async` or view output).  Looks in vectors, map
   values and seqs already realized."
  [x]
  (cond
    (marked? x) true
    (vector? x) (boolean (some drawn-content? x))
    (map? x)    (boolean (some drawn-content? (vals x)))
    (and (seq? x)
         (or (not (instance? clojure.lang.IPending x)) (realized? x)))
    (boolean (some drawn-content? x))
    :else       false))

(defn- check-instance-unique!
  [tab-id sid]
  (when-let [^java.util.Set acc context/*view-instance-ids*]
    (when-not (.add acc sid)
      (throw (ex-info (str "Duplicate region id " (pr-str sid)
                           " in one render — :key/:id values must be unique.")
                      {:hyper/region-id sid :hyper/tab-id tab-id})))))

(defn- reusable-instance!
  "View `f`'s stored instance `sid`, when this render reuses it: it was
   mounted from `f` since the tab's page last remounted.  Else unmounts any
   stale instance and returns nil."
  [app-state* tab-id sid f]
  (let [tab      (get (get @app-state* :tabs) tab-id)
        existing (get (get tab :views) sid)]
    (if (and existing
             (identical? f (:source-fn existing))
             (= (:mount-epoch tab 0) (:epoch existing)))
      existing
      (when existing
        (unmount-view! app-state* tab-id sid)
        nil))))

(defn- register-view-region!
  "Register the region view instance `entry` drew as subview `spec`, and
   record its element id on the instance, for partial renders that name the
   instance."
  [app-state* tab-id entry {:keys [instance-id html-id] :as spec}]
  (check-region-unique! tab-id html-id)
  (when (and entry (not= html-id (:html-id entry)))
    (swap! app-state* update-in [:tabs tab-id :views instance-id]
           #(some-> % (assoc :html-id html-id))))
  (register-subview! app-state* tab-id html-id spec))

(defn render-view!
  "Render the view `v` (`[f & args]`, `f` its fn) during a render, mounting
   or remounting its instance as needed (see the section comment).  Returns
   the realized hiccup, marked so enclosing regions do not walk it again.

   `opts` (used by `render-reactive!`):
   - :instance-id   the instance id, instead of one from scope and key;
   - :path          the region path for its body, instead of the instance id
                    added to the enclosing one;
   - :form-1?       call `f` as a form-1 view whatever it returns;
   - :plain-args?   its args hold no hiccup (see `drawn-content?`);
   - :tab-id, :app-state*  the render's, when the caller has them."
  ([v f] (render-view! v f nil))
  ([v f {:keys [instance-id path form-1? plain-args?] :as opts}]
   (let [[tab-id app-state*] (if-let [a (:app-state* opts)]
                               [(:tab-id opts) a]
                               (context/render-target! "view"))
         args                (subvec v 1)
         sid                 (or instance-id (view-id tab-id f (first args)))
         _                   (check-instance-unique! tab-id sid)
         existing            (reusable-instance! app-state* tab-id sid f)
         collector           (view-collector app-state*)
         path                (or path (conj (context/region-path) sid))
         ;; The view's cursor deps are its own: reading them does not make
         ;; the page depend on them.  Others are added as it watches them.
         rdp                 (cond-> (context/region-dep-paths)
                               existing (into (cursor-dep-path-xf app-state*) (:deps existing)))
         [body action-idx nested-ids rdp]
         (run-region-body path sid
                          (if existing
                            #(do (forms/skip-setup-actions! existing)
                                 ((render-call existing f args)))
                            ;; Mount in the region, so what setup draws or
                            ;; registers is in it.
                            #((mount-view! app-state* tab-id sid f args collector form-1?)))
                          {:watches   collector
                           :dep-paths rdp
                           :owner     (view-owner sid)})
         [entry dep-vals]    (update-view-deps! app-state* tab-id sid collector)
         [html-id hiccup]    (resolve-region-id nil sid nested-ids body)]
     (register-view-region! app-state* tab-id entry
                            (cond-> {:render-fn        (partial-render-fn app-state* tab-id sid f args)
                                     :instance-id      sid
                                     :view-scope       sid
                                     :deps             (:deps entry)
                                     :region-dep-paths rdp
                                     :html-id          html-id
                                     :region-path      path
                                     :action-idx       action-idx
                                     :nested-ids       nested-ids
                                     :on-change        :partial
                                     :scope            :render}
                              ;; A partial render of the view re-sends its args
                              ;; as they were, so regions drawn in them would be
                              ;; stale: it renders the page instead.
                              (and (not plain-args?) (drawn-content? args)) (assoc :escalate? true)
                              dep-vals (assoc :dep-vals dep-vals)))
     (mark-realized hiccup))))

;; ---------------------------------------------------------------------------
;; Single-subview wiring + introspection
;; ---------------------------------------------------------------------------

(defn mount-scoped-id
  "Build a subview id scoped to the current mount owner, so a middleware's
   watches/workers never collide with the leaf page's."
  [prefix tab-id token]
  (let [owner (context/mount-owner)]
    (if (and owner (not= :page owner))
      (str prefix tab-id "_" (hash owner) "_" token)
      (str prefix tab-id "_" token))))

(defn register-watch!
  "Register an external `source` as a full-render subview keyed by source
   identity (dedup), returning the subview id.  This is the shared primitive
   behind every kind of external-source watch:

   - `:mount` scope (default) — user `h/watch!` and route-level `:watches`;
     torn down when its mount owner (the page or an enclosing middleware)
     remounts or on tab disconnect.
   - `:tab` scope — framework watches (routes/head Vars, the component
     registry); set up once at SSE connect, torn down only on disconnect.

   A source watched via several paths collapses to a single subview (per mount
   owner) that triggers a full re-render on change and is wired by
   `setup-new-watches!`.

   `dep-vals`, when given, is `[value]`: the source's value when the render
   that depends on it read it.  Wiring the watch then re-renders if the
   source has changed since (see `wire-subview!`)."
  ([app-state* tab-id source]
   (register-watch! app-state* tab-id source :mount))
  ([app-state* tab-id source scope]
   (register-watch! app-state* tab-id source scope nil))
  ([app-state* tab-id source scope dep-vals]
   (let [owner (when (= :mount scope) (context/mount-owner))
         sid   (if owner
                 (mount-scoped-id "w_" tab-id (System/identityHashCode source))
                 (str "w_" tab-id "_" (System/identityHashCode source)))]
     (register-subview! app-state* tab-id sid
                        (cond-> {:deps [source] :on-change :full :scope scope}
                          owner    (assoc :owner owner)
                          dep-vals (assoc :dep-vals dep-vals)))
     sid)))

(defn wire-subview!
  "Wire a subview's dep watches when an SSE renderer is present: watch its
   deps when it has none watched yet, or watch its current deps instead of the
   watched ones when they differ.  A no-op before a renderer exists, so watches
   are kept while a tab is disconnected; the first full render with a renderer
   wires them.

   If a dep changed between the render and this wiring (e.g. an async fetch that
   landed before the watch was attached), fires the change once so the update is
   not missed.

   A view's region whose id is not its instance id takes over the watches
   attached when the instance mounted (see `attach-view-watches!`): they are
   removed once the region's own are attached."
  [app-state* tab-id sid]
  (when-let [{:keys [trigger-render! trigger-partial!]} (get-in @app-state* [:tabs tab-id :renderer])]
    (when-let [{:keys [deps on-change dep-vals instance-id]} (get-subview app-state* tab-id sid)]
      (let [watched (get-in @app-state* [:tabs tab-id :subview-watches sid])]
        (cond
          (and watched (not (same-deps? (vals watched) deps)))
          (rewire-subview! app-state* tab-id sid)

          (and (seq deps) (nil? watched))
          (do
            (setup-subview-watches! app-state* tab-id sid deps (or on-change :partial)
                                    trigger-render! trigger-partial!)
            ;; A fetch landing here can trip both the just-attached watch and this
            ;; check, firing two partials — that is deliberate: a redundant partial
            ;; is idempotent, whereas dropping the check would reopen a lost-update
            ;; race for a fetch that landed before the watch was attached.
            (when (and dep-vals (not= dep-vals (mapv peek-dep deps)))
              (if (= on-change :full) (trigger-render!) (trigger-partial! sid))))))
        ;; The region's watches hold the sources, so releasing these does not
        ;; dispose them.
      (when (and instance-id (not= instance-id sid)
                 (get-in @app-state* [:tabs tab-id :subview-watches sid])
                 (get-in @app-state* [:tabs tab-id :subview-watches instance-id]))
        (teardown-subview-watches! app-state* tab-id instance-id)))))

(defn wire-subviews!
  "Wire dep watches for a batch of subview ids when an SSE renderer is
   attached to `tab-id` (a no-op when detached)."
  [app-state* tab-id sids]
  (when (and (seq sids) (get-in @app-state* [:tabs tab-id :renderer]))
    (doseq [sid sids]
      (wire-subview! app-state* tab-id sid)))
  nil)

;; ---------------------------------------------------------------------------
;; Worker subviews (h/spawn!)
;; ---------------------------------------------------------------------------

(defn- remove-worker-subview!
  "Drop a finished worker's subview entry, if its tab and entry still exist."
  [app-state* tab-id sid]
  (swap! app-state* (fn [state]
                      (if (get-in state [:tabs tab-id :subviews sid])
                        (update-in state [:tabs tab-id :subviews] dissoc sid)
                        state))))

(defn spawn-worker!
  "Register (idempotently) a mount-scoped background-worker subview keyed by
   `sid`.  On first registration spawns a virtual thread that runs
   `worker-fn` with `*request*` rebound to this tab's context, stores the
   `Thread` as the subview `:resource`, and installs an `:unmount` that
   interrupts it.

   The worker runs on a fresh virtual thread, which starts with its own
   thread-locals, so:
   - `*request*` is rebound explicitly (like the `action` macro) so cursor
     reads/writes resolve to this tab;
   - the render guard sees a clean thread, so the worker may write cursors
     freely (the whole point of a worker);
   - cursor writes hit the live app-state directly.

   Mount-scoped: it survives the per-render sweep and is torn down only on
   page-view remount (navigation / handler redefinition) or tab disconnect,
   at which point `:unmount` interrupts the thread.

   Idempotent: a form-1 render body re-invokes `h/spawn!` on every render, so
   only the first occurrence (when `sid` is absent) actually spawns; later
   renders are a no-op.

   `opts`:
   - :remove-on-exit? — remove the subview entry when `worker-fn` returns or
     throws, so the `sid` is not kept for the rest of the mount."
  ([app-state* tab-id sid session-id worker-fn]
   (spawn-worker! app-state* tab-id sid session-id worker-fn nil))
  ([app-state* tab-id sid session-id worker-fn {:keys [remove-on-exit?]}]
   (context/note-registered! sid)
   (when-not (get-subview app-state* tab-id sid)
     (let [req        (context/context-request app-state* tab-id session-id)
           ;; The worker waits until its subview is registered, so removal on
           ;; exit can never run before the registration it removes.
           registered (promise)
           thread     (Thread/startVirtualThread
                        (fn []
                          (binding [context/*request* req]
                            (try
                              @registered
                              (worker-fn)
                              (catch InterruptedException _ nil)
                              (catch Throwable e
                                (t/error! {:id :hyper.error/spawn-worker} e))
                              (finally
                                (when remove-on-exit?
                                  (remove-worker-subview! app-state* tab-id sid)))))))]
       (try
         (register-subview! app-state* tab-id sid
                            {:scope    :mount
                             :owner    (context/mount-owner)
                             :resource thread
                             :unmount  (fn [^Thread t] (when t (.interrupt t)))})
         (finally
           (deliver registered true)))
       sid))))

;; ---------------------------------------------------------------------------
;; Async render-time data loading (h/async)
;; ---------------------------------------------------------------------------
;;
;; `h/async` is a render-time data loader = a `spawn!`-style worker + a backing
;; status *cell* (a plain atom) + a `reactive` region that depends on the cell.
;;
;; Coordination state lives at [:tabs id :async component-id]:
;;   {:cell <atom {:status ... :result ... :error ...}>
;;    :dep-vals <snapshot of user deps>
;;    :thread   <the in-flight fetch VirtualThread, or nil>}
;;
;; The watched re-render paths are :data/:route/:signals/:global (see
;; hyper.watch/setup-watchers!); the `:async` store lives outside them, so
;; writing it during a render is invisible to the re-render trigger — like the
;; :subviews store.  The cell itself is watched (a dep of the region subview),
;; so a worker writing it drives a targeted partial re-render.

(defn- start-async-fetch!
  "Spawn a `*request*`-rebound virtual thread that runs `fetch-fn` and writes
   the outcome into `cell` ({:status :ready :result v} on success;
   {:status :error :error e :result <prior>} on failure — prior result is kept
   so a UI can show stale data alongside an error).  An interrupt (supersede /
   teardown) leaves the cell untouched: the new fetch or teardown owns it.
   Records the thread in the async store so a later refetch/teardown can
   interrupt it."
  [app-state* tab-id session-id store-path cell fetch-fn]
  (let [req    (context/context-request app-state* tab-id session-id)
        thread (Thread/startVirtualThread
                 (fn []
                   (binding [context/*request* req]
                     (try
                       (let [v (fetch-fn)]
                         (reset! cell {:status :ready :result v}))
                       (catch InterruptedException _ nil)
                       (catch Throwable e
                         (swap! cell (fn [s] {:status :error :error e :result (:result s)}))
                         (t/error! {:id :hyper.error/async-fetch} e))))))]
    (swap! app-state* assoc-in (conj (vec store-path) :thread) thread)))

(defn- coordinate-async!
  "Ensure the async coordination store at `store-path` is current for this
   render and return the status `cell`.

   - First sighting: create the cell ({:status :loading}), snapshot deps, and
     spawn the fetch.
   - User deps changed since last render: stale-while-revalidate — mark the
     cell {:status :reloading :result <prior>}, interrupt the in-flight fetch,
     re-snapshot deps, and spawn a fresh fetch.
   - Otherwise: reuse the existing cell (no refetch)."
  [app-state* tab-id session-id store-path user-deps fetch-fn]
  (let [existing (get-in @app-state* store-path)
        cur-vals (mapv peek-dep user-deps)]
    (cond
      (nil? existing)
      (let [cell (atom {:status :loading})]
        (swap! app-state* assoc-in store-path {:cell cell :dep-vals cur-vals :thread nil})
        (start-async-fetch! app-state* tab-id session-id store-path cell fetch-fn)
        cell)

      (not= cur-vals (:dep-vals existing))
      (let [cell (:cell existing)]
        (swap! cell (fn [s] {:status :reloading :result (:result s)}))
        (when-let [^Thread old (:thread existing)] (.interrupt old))
        (swap! app-state* assoc-in store-path (assoc existing :dep-vals cur-vals))
        (start-async-fetch! app-state* tab-id session-id store-path cell fetch-fn)
        cell)

      :else
      (:cell existing))))

(defn render-async!
  "Render an `h/async` region during a full page render.

   Coordinates the backing fetch (see `coordinate-async!`), renders the body
   via `(render-fn @cell)` where `@cell` is the status map
   `{:status :loading|:reloading|:ready|:error :result … :error …}`, injects
   the component id for targeted partial fragments, and
   registers a render-scoped, partial-on-change subview whose deps are
   `[cell & user-deps]`:

   - a write to `cell` (the worker finishing) re-renders only this region;
   - a change to a user dep re-runs the body, whose coordination step detects
     the change and refetches (stale-while-revalidate).

   `:unmount` (run when the region is swept — it disappeared from the view
   tree — or on disconnect) interrupts any in-flight fetch and drops the
   coordination store.  The render body must return a single rooted hiccup
   element (as with `reactive`), so the id can be injected.  Returns the
   hiccup."
  [app-state* tab-id session-id key fallback-id user-deps fetch-fn render-fn]
  (let [token        (when (some? key) (key->token key))
        component-id (if token (scoped-id "async_" tab-id token) fallback-id)
        path         (cond-> (context/region-path) token (conj token))
        dep-paths    (into (context/region-dep-paths) (cursor-dep-path-xf app-state*) user-deps)
        store-path   [:tabs tab-id :async component-id]]
    (binding [context/*region* (context/region-with context/*region* {:dep-paths (volatile! dep-paths)})]
      (let [cell                         (coordinate-async! app-state* tab-id session-id
                                                            store-path user-deps fetch-fn)
            deps                         (into [cell] user-deps)
            ;; Snapshot deps before rendering, and render against the snapshot, so
            ;; the cached :dep-vals matches what the body shows.  A fetch that lands
            ;; after this is then a genuine change the watch (or wiring) reacts to.
            dep-vals                     (mapv peek-dep deps)
            [body action-idx nested-ids] (run-region-body path component-id #(render-fn (first dep-vals)))
            [id hiccup]                  (resolve-region-id component-id component-id nested-ids body)
            _                            (check-region-unique! tab-id id)
            ;; The stored render-fn re-coordinates (so a partial re-render from a
            ;; user-dep change still refetches) then renders the current status.
            thunk                        (fn []
                                           (let [cell (coordinate-async! app-state* tab-id session-id
                                                                         store-path user-deps fetch-fn)]
                                             (render-fn @cell)))]
        (register-subview! app-state* tab-id component-id
                           {:render-fn        thunk
                            :view-scope       component-id
                            :deps             deps
                            :dep-vals         dep-vals
                            :region-dep-paths dep-paths
                            :html-id          id
                            :region-path      path
                            :action-idx       action-idx
                            :nested-ids       nested-ids
                            :on-change        :partial
                            :scope            :render
                            :unmount          (fn [_]
                                                (let [{:keys [^Thread thread]} (get-in @app-state* store-path)]
                                                  (when thread (.interrupt thread)))
                                                (swap! app-state* update-in [:tabs tab-id :async] dissoc component-id))})
        (mark-realized hiccup)))))

(defn watched-sources
  "The distinct external sources watched via mount-scoped, full-render
   subviews (i.e. h/watch!).  Used by `hyper.test` to report a render's
   watches."
  [app-state* tab-id]
  (->> (get-in @app-state* [:tabs tab-id :subviews])
       vals
       (filter #(and (= :mount (:scope %)) (= :full (:on-change %))))
       (mapcat :deps)
       distinct
       vec))
