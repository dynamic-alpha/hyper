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
            [hyper.subview :as subview]
            [taoensso.telemere :as t]))

;; ---------------------------------------------------------------------------
;; form-3 — the View record
;; ---------------------------------------------------------------------------

(defrecord View [mount render unmount])

(defn view
  "Construct a form-3 `View` from a map.

   Keys:
   - :render  (required) `(fn [resource req] -> hiccup)`.  `resource` is the
              value returned by `:mount` (nil when there is no `:mount`).
   - :mount   (optional) `(fn [] -> resource)`.  Runs once when the view
              mounts.  Its return value is the resource threaded into
              `:render` and `:unmount`.
   - :unmount (optional) `(fn [resource] -> any)`.  Runs once when the view
              unmounts (route change, re-mount, or tab disconnect).

   A `View` is a distinct record type — not a bare map — so page dispatch
   can tell it apart unambiguously from a hiccup vector, a form-2 render
   fn, or a Ring response map."
  [{:keys [mount render unmount] :as spec}]
  (when-not (ifn? render)
    (throw (ex-info "hyper.lifecycle/view requires a :render function"
                    {:spec spec})))
  (->View mount render unmount))

(defn view?
  "True when x is a form-3 `View`."
  [x]
  (instance? View x))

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

(defn- safe
  "Call a 1-arg render fn with an error boundary, delegating to render-error-fn
   (an IFn `(fn [error req] -> hiccup)`) on failure — mirrors render/safe-render."
  [f render-error-fn req]
  (try
    (f req)
    (catch Exception e
      (t/error! {:id :hyper.error/render} e)
      (render-error-fn e req))))

(defn- run-mount
  "Run a form-3 :mount (if any) with effects allowed (guard disabled),
   returning the resource value threaded into render/unmount."
  [^View v]
  (binding [context/*render-guard* nil]
    (when-let [m (:mount v)] (m))))

(defn run-unmount!
  "Run a stored page-view's :unmount (form-3 only), with effects allowed.
   Swallows and logs exceptions so teardown never breaks a render or
   disconnect cleanup."
  [stored]
  (when-let [u (:unmount stored)]
    (binding [context/*render-guard* nil]
      (try
        (u (:resource stored))
        (catch Throwable e
          (t/error! {:id :hyper.error/view-unmount} e))))))

(defn- store-page-view!
  [app-state* tab-id m]
  (swap! app-state* assoc-in [:tabs tab-id :page-view] m)
  nil)

(defn- store-mw-view!
  [app-state* tab-id idx m]
  (swap! app-state* assoc-in [:tabs tab-id :mw-views idx] m)
  nil)

(defn- unmount-page-view!
  "Unmount a tab's stored page-view (form-3 :unmount + :page mount-scoped
   subviews) and remove it from app-state."
  [app-state* tab-id]
  (when-let [stored (get-in @app-state* [:tabs tab-id :page-view])]
    (run-unmount! stored)
    (subview/teardown-mount-scoped! app-state* tab-id :page)
    (swap! app-state* update-in [:tabs tab-id] dissoc :page-view))
  nil)

(defn- unmount-mw-view!
  "Unmount a tab's stored middleware view at `idx` (form-3 :unmount + its
   mount-scoped subviews) and remove it from app-state."
  [app-state* tab-id idx]
  (when-let [stored (get-in @app-state* [:tabs tab-id :mw-views idx])]
    (run-unmount! stored)
    (subview/teardown-mount-scoped! app-state* tab-id (:owner stored))
    (swap! app-state* update-in [:tabs tab-id :mw-views] dissoc idx))
  nil)

(defn teardown-page-view!
  "Tear down a tab's page-view and mounted render-middleware views (running
   form-3 :unmount innermost-first) and remove them.  Called from cleanup-tab!
   on disconnect."
  [app-state* tab-id]
  (when-let [stored (get-in @app-state* [:tabs tab-id :page-view])]
    (run-unmount! stored))
  (let [mw-views (get-in @app-state* [:tabs tab-id :mw-views])]
    (doseq [idx (reverse (sort (keys mw-views)))]
      (run-unmount! (get mw-views idx))))
  (swap! app-state* update-in [:tabs tab-id] dissoc :page-view :mw-views)
  nil)

(defn- with-active-guard
  "Run thunk `f` with `*render-guard*` in :active mode (same :level as the
   ambient guard, or nil when no guard is bound)."
  [f]
  (if-let [level (some-> context/*render-guard* deref :level)]
    (binding [context/*render-guard* (atom {:mode :active :level level :events []})]
      (f))
    (f)))

(defn- resolve-layer!
  "Call `f` on `req` under a fresh deferred render guard, detect form-1/2/3,
   commit via `commit!`, and return the rendered result.

   Form-2 setup and form-3 :mount effects are legal (local guard discarded).
   Form-1 effects are forwarded to the outer guard so they are flushed after
   the error boundary returns.  Form-2/3 render fns run under an active guard."
  [f req commit!]
  (let [outer-guard context/*render-guard*
        level       (some-> outer-guard deref :level)
        local-guard (when level (context/make-guard level))
        raw         (binding [context/*render-guard* local-guard]
                      (f req))]
    (cond
      (view? raw)
      (let [resource (run-mount raw)
            render'  (fn [r'] ((:render raw) resource r'))]
        (commit! {:form      :form-3
                  :render-fn render'
                  :resource  resource
                  :unmount   (:unmount raw)})
        (with-active-guard #(render' req)))

      (fn? raw)
      (do
        (commit! {:form :form-2 :render-fn raw})
        (with-active-guard #(raw req)))

      :else
      (do
        (commit! {:form :form-1})
        (when (and outer-guard local-guard)
          (when-let [events (seq (:events @local-guard))]
            (swap! outer-guard update :events into events)))
        raw))))

(defn- normalize-mw-specs
  [mw-specs path-params]
  (let [params (or path-params {})]
    (vec (map-indexed
           (fn [idx entry]
             (let [{:keys [mw param-keys]} (if (map? entry) entry {:mw entry :param-keys #{}})
                   mw-fn                   (if (var? mw) @mw mw)]
               {:idx         idx
                :mw-fn       mw-fn
                :path-params (select-keys params param-keys)
                :owner       [:mw idx]}))
           mw-specs))))

(defn- matching-mw-prefix
  "Length of the outermost prefix of `specs` whose `[mw-fn path-params]`
   matches `old-mw-views`."
  [old-mw-views specs]
  (loop [i 0]
    (if (= i (count specs))
      i
      (let [{:keys [mw-fn path-params]} (nth specs i)
            old                         (get old-mw-views i)]
        (if (and old
                 (identical? mw-fn (:source-fn old))
                 (= path-params (:path-params old)))
          (recur (inc i))
          i)))))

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
  (let [handler          (if (var? handler) @handler handler)
        path-params      (get-in @app-state* [:tabs tab-id :route :path-params])
        specs            (normalize-mw-specs mw-specs path-params)
        old-mw-views     (get-in @app-state* [:tabs tab-id :mw-views] {})
        old-page-view    (get-in @app-state* [:tabs tab-id :page-view])
        keep-prefix      (matching-mw-prefix old-mw-views specs)
        stale-mw-idxs    (->> (keys old-mw-views)
                              (filter #(>= % keep-prefix))
                              sort
                              reverse)
        outer-unchanged? (and (= keep-prefix (count specs))
                              (empty? stale-mw-idxs))
        same-page-mount? (and outer-unchanged?
                              old-page-view
                              (identical? handler (:source-fn old-page-view))
                              (= path-params (:path-params old-page-view)))]
    ;; Tear down superseded mounts innermost-first: page first, then stale
    ;; middleware layers from innermost to outermost.
    (when (and old-page-view (not same-page-mount?))
      (unmount-page-view! app-state* tab-id))
    (doseq [idx stale-mw-idxs]
      (unmount-mw-view! app-state* tab-id idx))

    (let [reached-mws   (volatile! #{})
          reached-page? (volatile! false)
          resolved-page (volatile! nil)
          resolved-mws  (volatile! {})
          leaf-fn       (if (and same-page-mount? (not= :form-1 (:form old-page-view)))
                          (fn [r]
                            (vreset! reached-page? true)
                            (binding [context/*mount-owner* :page]
                              (with-active-guard #((:render-fn old-page-view) r))))
                          (fn [r]
                            (vreset! reached-page? true)
                            (binding [context/*mount-owner* :page]
                              (if-let [{:keys [form render-fn]} @resolved-page]
                                (if (= :form-1 form)
                                  (with-active-guard #(handler r))
                                  (with-active-guard #(render-fn r)))
                                (resolve-layer!
                                  handler r
                                  (fn [pv]
                                    (vreset! resolved-page pv)
                                    (store-page-view! app-state* tab-id
                                                      (assoc pv
                                                             :source-fn   handler
                                                             :path-params path-params))))))))
          outer-fn      (reduce
                          (fn [inner-fn {:keys [idx mw-fn owner] mw-params :path-params}]
                            (let [old (when (< idx keep-prefix) (get old-mw-views idx))]
                              (if (and old (not= :form-1 (:form old)))
                                (do
                                  (reset! (:next-fn* old) inner-fn)
                                  (fn [r]
                                    (vswap! reached-mws conj idx)
                                    (binding [context/*mount-owner* owner]
                                      (with-active-guard #((:render-fn old) r)))))
                                (fn [r]
                                  (vswap! reached-mws conj idx)
                                  (binding [context/*mount-owner* owner]
                                    (if-let [{:keys [form render-fn next-fn*]} (get @resolved-mws idx)]
                                      (if (= :form-1 form)
                                        (with-active-guard #((mw-fn inner-fn) r))
                                        (do
                                          (reset! next-fn* inner-fn)
                                          (with-active-guard #(render-fn r))))
                                      (let [next-fn* (atom inner-fn)
                                            wrapped  (mw-fn (fn [r'] (@next-fn* r')))]
                                        (resolve-layer!
                                          wrapped r
                                          (fn [mv]
                                            (let [mv (assoc mv
                                                            :source-fn   mw-fn
                                                            :path-params mw-params
                                                            :next-fn*    next-fn*
                                                            :owner       owner)]
                                              (vswap! resolved-mws assoc idx mv)
                                              (store-mw-view! app-state* tab-id idx mv)))))))))))
                          leaf-fn
                          (reverse specs))
          body          (try
                          (safe outer-fn render-error-fn req)
                          (finally
                            ;; If an outer middleware short-circuited (e.g. redirect)
                            ;; or threw before reaching an inner mounted layer, tear
                            ;; down those unreached mounts innermost-first.
                            (when (and same-page-mount? (not @reached-page?))
                              (unmount-page-view! app-state* tab-id))
                            (doseq [idx   (reverse (range keep-prefix))
                                    :when (not (contains? @reached-mws idx))]
                              (unmount-mw-view! app-state* tab-id idx))))]
      ;; Flush any form-1 effects collected during this render and activate the
      ;; outer guard for lazy hiccup realization.
      (context/guard-flush-and-activate!)
      body)))
