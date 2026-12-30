(ns ^:no-doc hyper.lifecycle
  "View lifecycle vocabulary shared across page handlers (and, later,
   reactive sub-regions and async workers).

   Hyper page handlers climb a Reagent-style form ladder, chosen by the
   ownership question \"what does this view own?\":

   - **form-1** — owns nothing.  A pure `(fn [req] -> hiccup)`.  This is the
     default and needs nothing from this namespace.

   - **form-2** — owns only framework-managed subscriptions (auto-cleaned).
     The handler returns a *setup* closure that runs once per mount and
     returns the pure render fn:

       (fn [req]                 ;; setup — runs once, effects allowed
         (h/watch! some-source)
         (let [data* (h/tab-cursor :data)]
           (fn [req]             ;; render — runs every render, must be pure
             [:div @data*])))

   - **form-3** — owns an external resource that needs explicit teardown.
     The handler returns a `View` (via `view`) whose `:mount` allocates the
     resource and *returns* it; the framework threads that value into
     `:render` and `:unmount`:

       (h/view
         {:mount   (fn []         (open-conn! ...))
          :render  (fn [conn req] [:div (query conn)])
          :unmount (fn [conn]     (close! conn))})

   There is deliberately no per-view mutable `ctx` slot: the server is
   always in declarative-rerender mode, so a resource opened at mount,
   read during renders, and closed at unmount is simply a value threaded
   immutably through the lifecycle."
  (:require [hyper.context :as context]
            [hyper.forms :as forms]
            [hyper.render.error :as render.error]
            [hyper.subview :as subview]
            [taoensso.telemere :as t]))

;; ---------------------------------------------------------------------------
;; form-3 — the View record
;; ---------------------------------------------------------------------------

(def view
  "Construct a form-3 `View` from a map.  See `hyper.forms/view`."
  forms/view)

(def view?
  "True when x is a form-3 `View`."
  forms/view?)

;; ---------------------------------------------------------------------------
;; Page-view lifecycle dispatch (form-1 / form-2 / form-3)
;; ---------------------------------------------------------------------------
;;
;; A page's resolved lifecycle is stored at [:tabs tab-id :page-view]:
;;
;;   {:form      :form-1 | :form-2 | :form-3
;;    :source-fn <the route handler at mount> ;; mount-boundary identity
;;    :render-fn (fn [req] -> hiccup)         ;; the pure per-render fn
;;    :resource  <form-3 mount return value>  ;; form-3 only
;;    :unmount   (fn [resource] ...)}         ;; form-3 only
;;
;; The store lives directly on app-state* (a raw-atom swap!, like the
;; :subviews store) under a key NOT watched by setup-watchers!,
;; so writing it during a render never triggers a re-render loop.

(defn fatal-error?
  "True for JVM/thread-control throwables that must never be swallowed by a
   render error boundary.  Excludes AssertionError and StackOverflowError,
   which can originate from buggy render code and are recoverable."
  [^Throwable t]
  (or (and (instance? VirtualMachineError t)
           (not (instance? StackOverflowError t)))
      (instance? ThreadDeath t)
      (instance? InterruptedException t)))

(defn- safe
  "Call a 1-arg render fn with an error boundary, delegating to render-error-fn
   (an IFn `(fn [error req] -> hiccup)`) on failure — mirrors render/safe-render.
   Catches non-fatal Throwables (including AssertionError and StackOverflowError),
   marks `errored*` and `context/*render-errored*`, and falls back to
   `render.error/minimal` if `render-error-fn` itself throws."
  [f render-error-fn req errored*]
  (try
    (f req)
    (catch Throwable e
      (when (fatal-error? e) (throw e))
      (vreset! errored* true)
      (context/mark-render-errored!)
      (t/error! {:id :hyper.error/render} e)
      (let [err-fn (or render-error-fn render.error/minimal)]
        (try
          (err-fn e req)
          (catch Throwable e2
            (when (fatal-error? e2) (throw e2))
            (t/error! {:id  :hyper.error/render-error
                       :msg "Error in :render-error handler; falling back to minimal"}
                      e2)
            (render.error/minimal e req)))))))

(def run-unmount!
  "Run a stored page-view's :unmount (form-3 only), with effects allowed.
   See `hyper.forms/run-unmount!`."
  forms/run-unmount!)

(defn- slot-path
  "Path inside `[:tabs tab-id]` where a mount slot's view is stored."
  [slot]
  (if (= :page slot)
    [:page-view]
    [:mw-views (second slot)]))

(defn- get-slot
  [app-state* tab-id slot]
  (get-in @app-state* (into [:tabs tab-id] (slot-path slot))))

(defn- store-slot!
  [app-state* tab-id slot m]
  (when (not= m (get-slot app-state* tab-id slot))
    (swap! app-state* assoc-in (into [:tabs tab-id] (slot-path slot)) m))
  nil)

(defn- unmount-slot!
  "Run a slot's form-3 `:unmount`, tear down its mount-scoped subviews, and
   remove it from app-state.  Advances the tab's `:mount-epoch`, so the
   views drawn under the old mount remount too (see `subview/render-view!`)."
  [app-state* tab-id slot]
  (when-let [stored (get-slot app-state* tab-id slot)]
    (swap! app-state* update-in [:tabs tab-id :mount-epoch] (fnil inc 0))
    (run-unmount! stored)
    (subview/teardown-mount-scoped! app-state* tab-id slot)
    (let [p (slot-path slot)]
      (swap! app-state* update-in (into [:tabs tab-id] (pop p)) dissoc (peek p))))
  nil)

(defn- mounted-slots
  "Ordered vector of currently mounted slots for a tab, outermost to innermost
   (`[:mw 0]`, `[:mw 1]`, ..., `:page`)."
  [app-state* tab-id]
  (let [tab (get-in @app-state* [:tabs tab-id])]
    (cond-> (mapv (fn [idx] [:mw idx]) (sort (keys (:mw-views tab))))
      (:page-view tab) (conj :page))))

(defn teardown-page-view!
  "Tear down a tab's page-view and mounted render-middleware views (running
   form-3 :unmount innermost-first) and remove them.  Called from cleanup-tab!
   on disconnect."
  [app-state* tab-id]
  (doseq [slot (reverse (mounted-slots app-state* tab-id))]
    (run-unmount! (get-slot app-state* tab-id slot)))
  (swap! app-state* update-in [:tabs tab-id] dissoc :page-view :mw-views)
  nil)

(defn- resolve-layer!
  "Call `f` on `req` under a fresh deferred render guard, detect form-1/2/3,
   commit via `commit!`, and return the rendered result.

   Form-2 setup and form-3 :mount effects are legal (local guard discarded).
   Form-1 effects are forwarded to the outer guard so they are flushed after
   the error boundary returns.  Form-2/3 render fns run under an active guard."
  [f req commit!]
  (let [before            (forms/action-count)
        [raw local-guard] (context/run-with-deferred-guard #(f req))
        setup-n           (forms/setup-actions before)]
    (cond
      (view? raw)
      (let [resource (forms/run-mount raw)
            render'  (fn [r'] ((:render raw) resource r'))]
        (commit! {:form          :form-3
                  :setup-actions (forms/setup-actions before)
                  :render-fn     render'
                  :resource      resource
                  :unmount       (:unmount raw)})
        (context/with-active-guard #(render' req)))

      (fn? raw)
      (do
        (commit! {:form :form-2 :render-fn raw :setup-actions setup-n})
        (context/with-active-guard #(raw req)))

      :else
      (do
        (commit! {:form :form-1})
        (context/forward-guard-events! local-guard)
        raw))))

(defn- layer-specs
  "Build the uniform outermost-to-innermost vector of mount layers
   `[mw-0 ... mw-n page]` for this render."
  [mw-specs handler path-params]
  (let [params  (or path-params {})
        handler (if (var? handler) @handler handler)
        mws     (map-indexed
                  (fn [idx entry]
                    (let [{:keys [mw param-keys]} (if (map? entry) entry {:mw entry :param-keys #{}})
                          mw-fn                   (if (var? mw) @mw mw)]
                      {:slot        [:mw idx]
                       :source-fn   mw-fn
                       :path-params (select-keys params param-keys)
                       :wrap        mw-fn}))
                  mw-specs)]
    (conj (vec mws)
          {:slot        :page
           :source-fn   handler
           :path-params path-params
           :wrap        (constantly handler)})))

(defn- matching-prefix
  "Number of outermost mounted slots whose `[slot source-fn path-params]`
   still match `layers`."
  [app-state* tab-id old-slots layers]
  (loop [i 0]
    (if (or (= i (count old-slots)) (= i (count layers)))
      i
      (let [old-slot                             (nth old-slots i)
            {:keys [slot source-fn path-params]} (nth layers i)
            stored                               (when (= old-slot slot)
                                                   (get-slot app-state* tab-id slot))]
        (if (and stored
                 (identical? source-fn (:source-fn stored))
                 (= path-params (:path-params stored)))
          (recur (inc i))
          i)))))

(defn- reuse-layer-fn
  "Build the `(fn [req] ...)` for an already-mounted form-2/3 layer."
  [reached* slot {:keys [render-fn next-fn*] :as stored} inner-fn]
  (when next-fn*
    (reset! next-fn* inner-fn))
  (fn [r]
    (vswap! reached* conj slot)
    (forms/skip-setup-actions! stored)
    (binding [context/*region* (context/region-with context/*region* {:owner slot})]
      (context/with-active-guard #(render-fn r)))))

(defn- invoke-resolved-layer
  "Invoke a layer that was already resolved earlier in the same render."
  [{:keys [form render-fn next-fn*]} wrap inner-fn req]
  (if (= :form-1 form)
    (context/with-active-guard #((wrap inner-fn) req))
    (do
      (when next-fn* (reset! next-fn* inner-fn))
      (context/with-active-guard #(render-fn req)))))

(defn- resolve-layer-fn
  "Build the `(fn [req] ...)` for a layer that has not yet mounted: resolves
   form-1/2/3 on first call and caches the result for repeat calls within the
   same render."
  [app-state* tab-id reached* {:keys [slot source-fn path-params wrap]} inner-fn]
  (let [resolved* (volatile! nil)]
    (fn [r]
      (vswap! reached* conj slot)
      (binding [context/*region* (context/region-with context/*region* {:owner slot})]
        (if-let [entry @resolved*]
          (invoke-resolved-layer entry wrap inner-fn r)
          (let [next-fn* (when inner-fn (atom inner-fn))
                target   (wrap (when next-fn* (fn [r'] (@next-fn* r'))))]
            (resolve-layer!
              target r
              (fn [view]
                (let [entry (cond-> (assoc view
                                           :source-fn   source-fn
                                           :path-params path-params)
                              next-fn* (assoc :next-fn* next-fn*))]
                  (vreset! resolved* entry)
                  (store-slot! app-state* tab-id slot entry))))))))))

(defn- make-layer-fn
  "Build the `(fn [req] ...)` for one mount layer wrapping `inner-fn` (nil for
   the leaf page)."
  [app-state* tab-id reached* layer stored inner-fn]
  (if (and stored (not= :form-1 (:form stored)))
    (reuse-layer-fn reached* (:slot layer) stored inner-fn)
    (resolve-layer-fn app-state* tab-id reached* layer inner-fn)))

(defn render-page
  "Resolve and render a page handler (and its `:render-middleware` chain)
   through the form-1/2/3 ladder, managing per-tab mount lifecycles and the
   render purity guard.

   Returns the raw render result — a hiccup vector/seq, or a Ring response
   map (when a handler or middleware returns `{:status …}`), which the caller
   passes through unchanged.

   Arguments:
   - app-state*      — the app-state atom
   - tab-id          — the tab being rendered
   - handler         — the route's render fn (form-1/2/3 producer), already
                       re-resolved from live routes by the caller
   - req             — the request/context map
   - render-error-fn — `(fn [error req] -> hiccup)` error boundary
   - mw-specs        — sequence of render middleware fns or
                       `{:mw fn :param-keys #{...}}` maps, outermost first

   Mount boundaries:
   - Each `:render-middleware` layer is keyed on `[mw-fn prefix-path-params]`,
     where `prefix-path-params` are the path params from the Reitit route
     prefix where the middleware was declared (`{}` for handler-level
     middleware).  A middleware stays mounted across sibling route
     navigations within the same prefix params, keeping its form-3 resource
     and mount-scoped subviews (`h/watch!`, `h/spawn!`) alive.
   - The leaf page handler is keyed on `[handler path-params]`, and also
     remounts if any enclosing middleware remounted or left the chain.
   - Superseded mounts are unmounted innermost-first before the new mount
     runs.  Query-param changes re-render in place.  form-1 re-runs its body
     every render."
  [app-state* tab-id handler req render-error-fn mw-specs]
  (let [path-params (get-in @app-state* [:tabs tab-id :route :path-params])
        layers      (layer-specs mw-specs handler path-params)
        old-slots   (mounted-slots app-state* tab-id)
        keep-n      (matching-prefix app-state* tab-id old-slots layers)
        kept-slots  (subvec old-slots 0 keep-n)
        kept-views  (into {} (map (fn [slot] [slot (get-slot app-state* tab-id slot)])) kept-slots)]
    ;; Tear down superseded mounts innermost-first.
    (doseq [slot (reverse (subvec old-slots keep-n))]
      (unmount-slot! app-state* tab-id slot))

    (let [reached* (volatile! #{})
          errored* (volatile! false)
          outer-fn (reduce (fn [inner-fn layer]
                             (make-layer-fn app-state* tab-id reached* layer
                                            (get kept-views (:slot layer)) inner-fn))
                           nil
                           (reverse layers))
          ;; Realize the body here, so the views in it render under this
          ;; error boundary and before the guard activates.
          realized (fn [req]
                     (let [body (outer-fn req)]
                       (if (and (map? body) (:status body))
                         body
                         (subview/realize body))))
          body     (try
                     (safe realized render-error-fn req errored*)
                     (finally
                       ;; Tear down any previously-mounted layer that an outer
                       ;; middleware intentionally short-circuited past (e.g. a
                       ;; redirect).  When an outer layer threw, keep inner
                       ;; mounts and their watches alive so a watch trigger can
                       ;; re-render and recover.
                       (when-not @errored*
                         (doseq [slot  (reverse kept-slots)
                                 :when (not (contains? @reached* slot))]
                           (unmount-slot! app-state* tab-id slot)))))]
      (when-not @errored*
        (context/guard-flush-and-activate!))
      body)))
