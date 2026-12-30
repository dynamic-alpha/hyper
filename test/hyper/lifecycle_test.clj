(ns hyper.lifecycle-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hyper.core :as h]
            [hyper.lifecycle :as lifecycle]
            [hyper.render :as render]
            [hyper.render.error :as render.error]
            [hyper.server :as server]
            [hyper.state :as state]
            [hyper.subview :as subview]
            [hyper.test :as ht]
            [taoensso.telemere :as t]))

;; ---------------------------------------------------------------------------
;; View record (form-3 constructor)
;; ---------------------------------------------------------------------------

(deftest view-record
  (testing "view returns a View record, distinct from bare maps/hiccup"
    (let [v (h/view {:render (fn [_ _] [:div])})]
      (is (lifecycle/view? v))
      (is (not (lifecycle/view? {:render (fn [_ _] [:div])})))
      (is (not (lifecycle/view? [:div])))))

  (testing "view requires a :render fn"
    (is (thrown? clojure.lang.ExceptionInfo (h/view {:mount (fn [] :x)})))))

;; ---------------------------------------------------------------------------
;; form-2 — setup closure runs once per mount
;; ---------------------------------------------------------------------------

(deftest form-2-setup-runs-once
  (testing "the outer setup closure runs once across re-renders; inner is pure"
    (let [setup   (atom 0)
          ;; bound to a stable identity so the page-view fast-path engages
          handler (fn [_req]
                    (swap! setup inc)                  ;; setup effect (once)
                    (let [n* (h/tab-cursor :n 0)]
                      (fn [_req] [:div "n=" @n*])))    ;; pure inner render
          r1      (ht/test-page handler)
          app     (:app-state r1)
          _r2     (ht/test-page handler {:app-state app})
          r3      (ht/test-page handler {:app-state app})]
      (is (= 1 @setup) "setup ran exactly once across three renders")
      (is (= :form-2 (get-in @app [:tabs "test-tab" :page-view :form])))
      (is (str/includes? (:body-html r1) "n=0"))
      (is (str/includes? (:body-html r3) "n=0"))))

  (testing "a different handler identity re-runs setup (re-mount)"
    (let [setup    (atom 0)
          mk       (fn [] (fn [_req]
                            (swap! setup inc)
                            (fn [_req] [:div "x"])))
          handler1 (mk)
          handler2 (mk)
          r1       (ht/test-page handler1)
          app      (:app-state r1)
          _        (ht/test-page handler1 {:app-state app})  ;; fast-path
          _        (ht/test-page handler2 {:app-state app})] ;; re-mount
      (is (= 2 @setup)))))

(defn- redef-page [_req] (fn [_req] [:div "old"]))

(deftest form-2-var-redefinition-remounts
  (testing "a Var handler keeps its mount until the Var is redefined"
    (let [original @#'redef-page
          setup    (atom 0)
          mk       (fn [label] (fn [_req]
                                 (swap! setup inc)
                                 (fn [_req] [:div label])))]
      (try
        (alter-var-root #'redef-page (constantly (mk "old")))
        (let [r1  (ht/test-page #'redef-page)
              app (:app-state r1)
              r2  (ht/test-page #'redef-page {:app-state app})]
          (is (= 1 @setup) "unchanged Var takes the fast path")
          (is (str/includes? (:body-html r2) "old"))
          (alter-var-root #'redef-page (constantly (mk "new")))
          (let [r3 (ht/test-page #'redef-page {:app-state app})]
            (is (= 2 @setup) "redefined Var remounts")
            (is (str/includes? (:body-html r3) "new"))))
        (finally
          (alter-var-root #'redef-page (constantly original)))))))

;; ---------------------------------------------------------------------------
;; form-3 — mount/render/unmount lifecycle
;; ---------------------------------------------------------------------------

(deftest form-3-mount-render-unmount
  (testing "mount runs once, render reads the resource, unmount disposes it"
    (let [mounts   (atom 0)
          unmounts (atom 0)
          handler  (fn [_req]
                     (h/view
                       {:mount   (fn [] (swap! mounts inc) {:conn :open})
                        :render  (fn [res _req] [:div "conn=" (str (:conn res))])
                        :unmount (fn [_res] (swap! unmounts inc))}))
          r1       (ht/test-page handler)
          app      (:app-state r1)
          r2       (ht/test-page handler {:app-state app})]
      (is (= 1 @mounts) "mount ran once across two renders")
      (is (= 0 @unmounts))
      (is (str/includes? (:body-html r1) "conn=:open"))
      (is (str/includes? (:body-html r2) "conn=:open"))
      (is (= :form-3 (get-in @app [:tabs "test-tab" :page-view :form])))
      ;; teardown (as cleanup-tab! does on disconnect)
      (lifecycle/teardown-page-view! app "test-tab")
      (is (= 1 @unmounts) "unmount ran once on teardown")
      (is (nil? (get-in @app [:tabs "test-tab" :page-view])))))

  (testing "a view without :mount renders with a nil resource"
    (let [r (ht/test-page (fn [_req]
                            (h/view {:render (fn [res _req]
                                               [:div "res=" (pr-str res)])})))]
      (is (str/includes? (:body-html r) "res=nil"))))

  (testing "unmount can read session cursors and h/env during disconnect teardown"
    (let [seen    (atom ::unset)
          seen-db (atom ::unset)
          handler (fn [_req]
                    (h/view
                      {:render  (fn [_res _req] [:div "ok"])
                       :unmount (fn [_res]
                                  (reset! seen (some-> @(h/session-cursor :user) :name))
                                  (reset! seen-db (h/env :db)))}))
          r       (ht/test-page handler {:cursors {:session {:user {:name "alice"}}}})
          app     (:app-state r)]
      ;; Mirror the per-tab env the framework stashes on each HTTP request.
      (swap! app assoc-in [:tabs "test-tab" :env] {:db :prod})
      (server/cleanup-tab! app "test-tab")
      (is (= "alice" @seen) "unmount saw the session-cursor value")
      (is (= :prod @seen-db) "unmount saw :hyper/env via h/env")
      (is (nil? (get-in @app [:tabs "test-tab" :page-view]))))))

;; ---------------------------------------------------------------------------
;; Render purity guard
;; ---------------------------------------------------------------------------

(defn- error-app []
  (doto (atom (state/init-state))
    (swap! assoc :render-guard :error)))

(deftest render-guard
  (testing "default-init (default-value arg) is NOT a mutation — no error"
    (let [r (ht/test-page (fn [_req]
                            (let [n* (h/tab-cursor :n 0)]
                              [:div (str @n*)]))
                          {:app-state (error-app)})]
      (is (str/includes? (:body-html r) "0"))))

  (testing "cursor mutation in a render body throws at :render-guard :error"
    (is (thrown-with-msg?
          clojure.lang.ExceptionInfo #"Effect during render"
          (ht/test-page (fn [_req]
                          (reset! (h/tab-cursor :n 0) 5)
                          [:div])
                        {:app-state (error-app)}))))

  (testing "at the default :warn level the mutation is allowed (still applied)"
    (let [r (ht/test-page (fn [_req]
                            (reset! (h/tab-cursor :n 0) 5)
                            [:div]))]
      (is (= 5 (get-in r [:cursors :tab :n]))))))

(deftest mount-watch-derived-cursor
  (testing "a form-3 mount that creates a defaulted source cursor and a watch
            deriving into a second cursor renders without a guard error, and
            the derived value lands (missionary-style DAG on cursors)"
    (let [app     (error-app)
          handler (fn [_req]
                    (h/view
                      {:mount   (fn []
                                  (let [_entry* (h/tab-cursor :entry {:side :buy})
                                        alloc*  (h/tab-cursor :alloc)]
                                    (add-watch app ::derive
                                               (fn [_ _ old new]
                                                 (let [p [:tabs "test-tab" :data :entry]]
                                                   (when (not= (get-in old p) (get-in new p))
                                                     (reset! alloc* :computed)))))
                                    nil))
                       :render  (fn [_res _req] [:div "ok"])
                       :unmount (fn [_res] (remove-watch app ::derive))}))
          r       (ht/test-page handler {:app-state app})]
      (is (str/includes? (:body-html r) "ok"))
      (is (= {:side :buy} (get-in r [:cursors :tab :entry])))
      (is (= :computed (get-in r [:cursors :tab :alloc]))
          "derived cursor written by the watch during the mount flush"))))

;; ---------------------------------------------------------------------------
;; watch! as a mount-scoped subview (Phase C)
;; ---------------------------------------------------------------------------

(deftest form-2-watch-persists-across-renders
  (testing "a form-2 setup watch! registers one mount-scoped subview that
            survives per-render sweeps"
    (let [src     (atom 0)
          handler (fn [_req]
                    (h/watch! src)                    ;; setup — runs once
                    (fn [_req] [:div "v=" @src]))     ;; pure render
          r1      (ht/test-page handler)
          app     (:app-state r1)
          _       (ht/test-page handler {:app-state app})
          r3      (ht/test-page handler {:app-state app})
          subs    (get-in @app [:tabs "test-tab" :subviews])]
      (is (= 1 (count subs)) "one watch subview after three renders")
      (let [sv (first (vals subs))]
        (is (= :mount (:scope sv)) "watch subview is mount-scoped")
        (is (= :full (:on-change sv)) "watch subview triggers full renders"))
      (is (= [src] (subview/watched-sources app "test-tab")))
      (is (= [src] (:watches r3)) "test-page reports the watched source"))))

(deftest form-2-watch-torn-down-on-nav
  (testing "navigating (handler identity change) tears down the old watch and
            registers the new one"
    (let [src-a     (atom 0)
          src-b     (atom 0)
          handler-a (fn [_req] (h/watch! src-a) (fn [_req] [:div "A"]))
          handler-b (fn [_req] (h/watch! src-b) (fn [_req] [:div "B"]))
          r1        (ht/test-page handler-a)
          app       (:app-state r1)]
      (is (= [src-a] (subview/watched-sources app "test-tab")))
      ;; "navigate" — a different handler identity remounts the page-view
      (ht/test-page handler-b {:app-state app})
      (is (= [src-b] (subview/watched-sources app "test-tab"))
          "old watch (src-a) torn down on remount; new watch (src-b) live"))))

(deftest reactive-swept-while-watch-survives
  (testing "a disappearing reactive subview is swept while a sibling watch
            subview survives"
    (let [src     (atom 0)
          handler (fn [_req]
                    (h/watch! src)                    ;; mount-scoped
                    (let [show?* (h/tab-cursor :show? true)]
                      (fn [_req]
                        [:div
                         (when @show?*
                           (h/reactive [(h/tab-cursor :x 0)]
                                       [:p "shown"]))])))
          r1      (ht/test-page handler)
          app     (:app-state r1)]
      (is (= 2 (count (get-in @app [:tabs "test-tab" :subviews])))
          "watch + reactive subviews both present")
      ;; Hide the reactive block and re-render
      (swap! app assoc-in [:tabs "test-tab" :data :show?] false)
      (ht/test-page handler {:app-state app})
      (let [subs (get-in @app [:tabs "test-tab" :subviews])]
        (is (= 1 (count subs)) "reactive swept, watch survives")
        (is (= :mount (:scope (first (vals subs)))))
        (is (= [src] (subview/watched-sources app "test-tab")))))))

;; ---------------------------------------------------------------------------
;; Mount boundary keyed on [handler path-params]
;; ---------------------------------------------------------------------------

(defn- detail-route
  ([id] (detail-route id nil))
  ([id q] {:name         :detail
           :path         (str "/detail/" id)
           :path-params  {:id id}
           :query-params (if q {:q q} {})}))

(deftest path-param-change-remounts-form-2-and-resubscribes-watch
  (testing "a path-param change remounts a form-2 page-view, re-running setup so
            a path-param-derived watch re-subscribes to the new source"
    (let [sources {"a" (atom {:id "a"}) "b" (atom {:id "b"})}
          handler (fn [req]
                    (let [id  (get-in req [:hyper/route :path-params :id])
                          src (get sources id)]
                      (h/watch! src)                          ;; form-2 setup
                      (fn [_req] [:div "id=" (:id @src)])))   ;; pure render
          r1      (ht/test-page handler {:route (detail-route "a")})
          app     (:app-state r1)]
      (is (str/includes? (:body-html r1) "id=a"))
      (is (= [(sources "a")] (subview/watched-sources app "test-tab")))
      ;; same handler, different :id path-param => remount
      (let [r2 (ht/test-page handler {:app-state app :route (detail-route "b")})]
        (is (str/includes? (:body-html r2) "id=b")
            "form-2 setup re-ran on the path-param change (render is current)")
        (is (= [(sources "b")] (subview/watched-sources app "test-tab"))
            "old watch torn down; only the new path-param's source is watched")))))

(deftest path-param-change-tears-down-stale-form-1-watch
  (testing "a form-1 body watch keyed on a path-param does not accumulate stale
            subscriptions across a path-param change (the remount tears down the old)"
    (let [sources {"a" (atom {:id "a"}) "b" (atom {:id "b"})}
          handler (fn [req]
                    (let [id  (get-in req [:hyper/route :path-params :id])
                          src (get sources id)]
                      (h/watch! src)                          ;; form-1 body
                      [:div "id=" (:id @src)]))
          r1      (ht/test-page handler {:route (detail-route "a")})
          app     (:app-state r1)
          r2      (ht/test-page handler {:app-state app :route (detail-route "b")})]
      (is (str/includes? (:body-html r2) "id=b"))
      (is (= [(sources "b")] (subview/watched-sources app "test-tab"))
          "only the current path-param's source is watched — no [a b] accumulation"))))

(deftest query-param-change-does-not-remount
  (testing "a query-param-only change re-renders without remounting (form-3
            resource preserved); a path-param change remounts (resource rebuilt)"
    (let [mounts   (atom 0)
          unmounts (atom 0)
          handler  (fn [req]
                     (let [id (get-in req [:hyper/route :path-params :id])]
                       (h/view
                         {:mount   (fn [] (swap! mounts inc) {:id id})
                          :render  (fn [res req]
                                     [:div "id=" (:id res)
                                      " q=" (str (get-in req [:hyper/route :query-params :q]))])
                          :unmount (fn [_] (swap! unmounts inc))})))
          r1       (ht/test-page handler {:route (detail-route "a" "x")})
          app      (:app-state r1)]
      (is (= 1 @mounts))
      (is (str/includes? (:body-html r1) "id=a"))
      ;; query-param-only change: MUST NOT remount
      (let [r2 (ht/test-page handler {:app-state app :route (detail-route "a" "y")})]
        (is (= 1 @mounts) "query-param change did not remount")
        (is (= 0 @unmounts) "form-3 resource preserved across the query-param change")
        (is (str/includes? (:body-html r2) "id=a"))
        (is (str/includes? (:body-html r2) "q=y") "render updated without a remount"))
      ;; path-param change: MUST remount and rebuild the resource
      (let [r3 (ht/test-page handler {:app-state app :route (detail-route "b" "y")})]
        (is (= 2 @mounts) "path-param change remounted")
        (is (= 1 @unmounts) "old resource unmounted")
        (is (str/includes? (:body-html r3) "id=b"))))))

;; ---------------------------------------------------------------------------
;; Render middleware sees rendered hiccup for every page form
;; ---------------------------------------------------------------------------

(defn- layout [handler] (fn [req] [:div.frame (handler req)]))

(def ^:private framed "<div class=\"frame\"><p>hi</p></div>")

(deftest layout-middleware-wraps-every-form
  (doseq [[form handler] {:form-1 (fn [_req] [:p "hi"])
                          :form-2 (fn [_req] (fn [_req] [:p "hi"]))
                          :form-3 (fn [_req] (h/view {:render (fn [_ _] [:p "hi"])}))}]
    (testing (str form " on the first and a later render")
      (let [opts {:render-middleware [layout]}
            r1   (ht/test-page handler opts)
            app  (:app-state r1)
            r2   (ht/test-page handler (assoc opts :app-state app))]
        (is (= framed (:body-html r1)))
        (is (= framed (:body-html r2)))
        (is (= form (get-in @app [:tabs "test-tab" :page-view :form])))))))

(defn- twice
  "Middleware calling the handler twice, with a different req each time."
  [handler]
  (fn [req]
    [:div (handler (assoc req ::n 1)) (handler (assoc req ::n 2))]))

(deftest middleware-calling-handler-twice
  (testing "form-2 setup runs once; each call renders with its own req"
    (let [setups  (atom 0)
          handler (fn [_req]
                    (swap! setups inc)
                    (fn [req] [:p (::n req)]))
          r1      (ht/test-page handler {:render-middleware [twice]})
          r2      (ht/test-page handler {:render-middleware [twice]
                                         :app-state         (:app-state r1)})]
      (is (= 1 @setups))
      (is (= "<div><p>1</p><p>2</p></div>" (:body-html r1) (:body-html r2)))))

  (testing "form-3 :mount runs once; each call renders with its own req"
    (let [mounts  (atom 0)
          handler (fn [_req]
                    (h/view {:mount  (fn [] (swap! mounts inc) :res)
                             :render (fn [res req] [:p (name res) (::n req)])}))
          r1      (ht/test-page handler {:render-middleware [twice]})
          r2      (ht/test-page handler {:render-middleware [twice]
                                         :app-state         (:app-state r1)})]
      (is (= 1 @mounts))
      (is (= "<div><p>res1</p><p>res2</p></div>" (:body-html r1) (:body-html r2)))))

  (testing "form-1 runs its body on each call, with its own req"
    (let [calls (atom 0)
          r     (ht/test-page (fn [req] (swap! calls inc) [:p (::n req)])
                              {:render-middleware [twice]})]
      (is (= 2 @calls))
      (is (= "<div><p>1</p><p>2</p></div>" (:body-html r))))))

(defn- require-user [handler]
  (fn [req]
    (if @(h/session-cursor :user)
      (handler req)
      {:status 302 :headers {"Location" "/login"} :body ""})))

(deftest short-circuiting-middleware-stores-no-page-view
  (testing "a form-3 page behind a redirect mounts only once let through"
    (let [mounts  (atom 0)
          handler (fn [_req]
                    (h/view {:mount  (fn [] (swap! mounts inc) :res)
                             :render (fn [_ _] [:p "hi"])}))
          app     (atom (state/init-state))
          opts    {:render-middleware [require-user layout] :app-state app}
          r1      (ht/test-page handler opts)]
      (is (= 302 (:status r1)))
      (is (= 0 @mounts))
      (is (nil? (get-in @app [:tabs "test-tab" :page-view])))
      (let [r2 (ht/test-page handler (assoc opts :cursors {:session {:user "alice"}}))]
        (is (= framed (:body-html r2)))
        (is (= 1 @mounts))
        (is (= :form-3 (get-in @app [:tabs "test-tab" :page-view :form]))))))

  (testing "a superseded form-3 mount is unmounted once when the next page redirects"
    (let [unmounts (atom 0)
          page-a   (fn [_req]
                     (h/view {:render  (fn [_ _] [:p "a"])
                              :unmount (fn [_] (swap! unmounts inc))}))
          r1       (ht/test-page page-a)
          app      (:app-state r1)
          r2       (ht/test-page (fn [_req] [:p "b"])
                                 {:app-state         app
                                  :render-middleware [require-user]})]
      (is (= 302 (:status r2)))
      (is (= 1 @unmounts))
      (is (nil? (get-in @app [:tabs "test-tab" :page-view])))
      (lifecycle/teardown-page-view! app "test-tab")
      (is (= 1 @unmounts) "not unmounted again on disconnect"))))

(def ^:private ^:dynamic *from-middleware* nil)

(defn- bind-value [handler]
  (fn [req]
    (binding [*from-middleware* :bound]
      (handler req))))

(deftest middleware-bindings-visible-during-setup-and-mount
  (testing "form-2 setup"
    (let [seen (atom nil)]
      (ht/test-page (fn [_req]
                      (reset! seen *from-middleware*)
                      (fn [_req] [:p "hi"]))
                    {:render-middleware [bind-value]})
      (is (= :bound @seen))))

  (testing "form-3 :mount"
    (let [seen (atom nil)]
      (ht/test-page (fn [_req]
                      (h/view {:mount  (fn [] (reset! seen *from-middleware*))
                               :render (fn [_ _] [:p "hi"])}))
                    {:render-middleware [bind-value]})
      (is (= :bound @seen)))))

(deftest throwing-setup-or-mount-under-middleware
  (testing "a throwing form-2 setup or form-3 :mount renders the error page and stores nothing"
    (doseq [handler [(fn [_req] (throw (ex-info "setup" {})))
                     (fn [_req] (h/view {:mount  (fn [] (throw (ex-info "mount" {})))
                                         :render (fn [_ _] [:p "hi"])}))]]
      (let [app (atom (state/init-state))
            r   (ht/test-page handler {:app-state app :render-middleware [layout]})]
        (is (str/includes? (:body-html r) "Something went wrong"))
        (is (nil? (get-in @app [:tabs "test-tab" :page-view]))))))

  (testing "a form-3 whose first render throws keeps its mount for unmount"
    (let [unmounts (atom 0)
          app      (atom (state/init-state))
          r        (ht/test-page (fn [_req]
                                   (h/view {:mount   (fn [] :res)
                                            :render  (fn [_ _] (throw (ex-info "render" {})))
                                            :unmount (fn [_] (swap! unmounts inc))}))
                                 {:app-state app :render-middleware [layout]})]
      (is (str/includes? (:body-html r) "Something went wrong"))
      (is (= :form-3 (get-in @app [:tabs "test-tab" :page-view :form])))
      (lifecycle/teardown-page-view! app "test-tab")
      (is (= 1 @unmounts)))))

(deftest render-guard-with-middleware
  (testing "form-2 setup effects are allowed"
    (let [r (ht/test-page (fn [_req]
                            (reset! (h/tab-cursor :n 0) 5)
                            (fn [_req] [:p "hi"]))
                          {:app-state (error-app) :render-middleware [layout]})]
      (is (= framed (:body-html r)))
      (is (= 5 (get-in r [:cursors :tab :n])))))

  (testing "form-3 construction effects are allowed"
    (let [r (ht/test-page (fn [_req]
                            (reset! (h/tab-cursor :n 0) 5)
                            (h/view {:render (fn [_ _] [:p "hi"])}))
                          {:app-state (error-app) :render-middleware [layout]})]
      (is (= framed (:body-html r)))))

  (testing "a form-2 render fn runs under the active guard"
    (let [r (ht/test-page (fn [_req]
                            (fn [_req]
                              (reset! (h/tab-cursor :n 0) 5)
                              [:p "hi"]))
                          {:app-state (error-app) :render-middleware [layout]})]
      (is (str/includes? (:body-html r) "Something went wrong"))))

  (testing "form-1 body effects are flushed"
    (is (thrown-with-msg?
          clojure.lang.ExceptionInfo #"Effect during render"
          (ht/test-page (fn [_req]
                          (reset! (h/tab-cursor :n 0) 5)
                          [:p "hi"])
                        {:app-state (error-app) :render-middleware [layout]}))))

  (testing "the middleware's own effects are reported, setup effects are not"
    (let [mw       (fn [handler]
                     (fn [req]
                       (reset! (h/tab-cursor :mw 0) 1)
                       (handler req)))
          warnings (fn [handler]
                     (->> (t/with-signals
                            (ht/test-page handler {:render-middleware [mw]}))
                          :signals
                          (filter #(= :hyper.warn/effect-in-render (:id %)))
                          count))]
      (is (= 1 (warnings (fn [_req]
                           (reset! (h/tab-cursor :setup 0) 1)
                           (fn [_req] [:p "hi"])))))
      (is (= 1 (warnings (fn [_req]
                           (reset! (h/tab-cursor :setup 0) 1)
                           (h/view {:render (fn [_ _] [:p "hi"])})))))
      (is (= 2 (warnings (fn [_req]
                           (reset! (h/tab-cursor :body 0) 1)
                           [:p "hi"])))))))

;; ---------------------------------------------------------------------------
;; Render middleware lifecycle (form-1 / form-2 / form-3, route-prefix scoped)
;; ---------------------------------------------------------------------------

(deftest render-middleware-form-2-and-form-3-lifecycle
  (testing "form-2 middleware runs setup once and render on each render; setup effects are legal"
    (let [setups (atom 0)
          mw     (fn [handler]
                   (fn [_req]
                     (swap! setups inc)
                     (reset! (h/tab-cursor :mw-init 0) 42)
                     (fn [req]
                       [:div.shell {:data-init @(h/tab-cursor :mw-init)}
                        (handler req)])))
          page   (fn [_req] [:p "body"])
          app    (error-app)
          r1     (ht/test-page page {:app-state app :render-middleware [mw]})
          r2     (ht/test-page page {:app-state app :render-middleware [mw]})]
      (is (= 1 @setups))
      (is (= 42 (get-in r1 [:cursors :tab :mw-init])))
      (is (= "<div class=\"shell\" data-init=\"42\"><p>body</p></div>"
             (:body-html r1) (:body-html r2)))))

  (testing "form-2 middleware render fn runs under the active render guard"
    (let [mw   (fn [handler]
                 (fn [_req]
                   (fn [req]
                     (reset! (h/tab-cursor :illegal 0) 1)
                     (handler req))))
          page (fn [_req] [:p "body"])
          r    (ht/test-page page {:app-state (error-app) :render-middleware [mw]})]
      (is (str/includes? (:body-html r) "Something went wrong"))))

  (testing "form-3 middleware mounts once, threads resource, and unmounts on disconnect"
    (let [events (atom [])
          mw     (fn [handler]
                   (fn [_req]
                     (h/view
                       {:mount   (fn [] (swap! events conj :mw-mount) :conn)
                        :render  (fn [conn req] [:div.shell (name conn) (handler req)])
                        :unmount (fn [conn] (swap! events conj [:mw-unmount conn]))})))
          page   (fn [_req]
                   (h/view
                     {:mount   (fn [] (swap! events conj :page-mount) :pg)
                      :render  (fn [pg _] [:p (name pg)])
                      :unmount (fn [pg] (swap! events conj [:page-unmount pg]))}))
          app    (atom (state/init-state))
          r1     (ht/test-page page {:app-state app :render-middleware [mw]})
          r2     (ht/test-page page {:app-state app :render-middleware [mw]})]
      (is (= "<div class=\"shell\">conn<p>pg</p></div>" (:body-html r1) (:body-html r2)))
      (is (= [:mw-mount :page-mount] @events))
      (lifecycle/teardown-page-view! app "test-tab")
      (is (= [:mw-mount :page-mount [:page-unmount :pg] [:mw-unmount :conn]] @events)
          "teardown unmounts innermost-first (page before middleware)"))))

(defn- nav-session
  "Helper returning `[get-path! navigate! render! app*]` for a handler with
   nested routes, keeping the session cookie across requests."
  [routes & {:as opts}]
  (let [app*    (or (:app-state opts) (atom (state/init-state)))
        handler (apply h/create-handler routes :app-state app* (mapcat identity (dissoc opts :app-state)))
        cookie  (atom nil)
        call!   (fn [req]
                  (let [resp (handler (cond-> req
                                        @cookie (assoc-in [:headers "cookie"] @cookie)))]
                    (when-let [sc (some #(re-find #"^hyper-session=[^;]+" %)
                                        (get-in resp [:headers "Set-Cookie"]))]
                      (reset! cookie sc))
                    resp))]
    {:app*      app*
     :get!      (fn [uri]
                  (call! {:request-method :get :uri uri :query-string "tab-id=T"}))
     :navigate! (fn [path]
                  (let [resp (call! {:request-method :post
                                     :uri            "/hyper/navigate"
                                     :query-string   (str "tab-id=T&path=" path)})]
                    (assert (= 200 (:status resp)) (str "navigate failed: " resp))
                    (render/render-tab app* (get-in @app* [:tabs "T" :session-id]) "T")))}))

(deftest render-middleware-persists-across-sibling-navigations
  (let [events                        (atom [])
        shared-feed                   (atom 0)
        page-feed                     (atom 0)
        mw-worker-int                 (promise)
        pg-worker-int                 (promise)
        wrap-tenant                   (fn [handler]
                                        (fn [req]
                                          (let [tenant (get-in req [:hyper/route :path-params :tenant])]
                                            (h/view
                                              {:mount   (fn []
                                                          (swap! events conj [:tenant-mount tenant])
                                                          (h/watch! shared-feed)
                                                          (h/spawn! (fn []
                                                                      (try
                                                                        (Thread/sleep 60000)
                                                                        (catch InterruptedException _
                                                                          (deliver mw-worker-int tenant)))))
                                                          tenant)
                                               :render  (fn [t req]
                                                          [:div.shell {:data-tenant t
                                                                       :data-active (name (get-in req [:hyper/route :name]))}
                                                           (handler req)])
                                               :unmount (fn [t]
                                                          (swap! events conj [:tenant-unmount t]))}))))
        tasks-page                    (fn [_req]
                                        (h/view
                                          {:mount   (fn []
                                                      (swap! events conj :tasks-mount)
                                                      (h/watch! shared-feed)
                                                      (h/watch! page-feed)
                                                      (h/spawn! (fn []
                                                                  (try
                                                                    (Thread/sleep 60000)
                                                                    (catch InterruptedException _
                                                                      (deliver pg-worker-int true)))))
                                                      :tasks-res)
                                           :render  (fn [_ _] [:main "tasks"])
                                           :unmount (fn [_] (swap! events conj :tasks-unmount))}))
        task-page                     (fn [req]
                                        [:main (str "task-" (get-in req [:hyper/route :path-params :task-id]))])
        settings-page                 (fn [_req]
                                        [:main "settings"])
        login-page                    (fn [_req]
                                        [:main "login"])
        routes                        [["/:tenant" {:render-middleware [wrap-tenant]}
                                        ["/tasks"          {:name :tasks :get tasks-page}]
                                        ["/tasks/:task-id" {:name :task :get task-page}]
                                        ["/settings"       {:name :settings :get settings-page}]]
                                       ["/login"           {:name :login :get login-page}]]
        {:keys [app* get! navigate!]} (nav-session routes)]

    (testing "initial load mounts tenant middleware and tasks page"
      (let [resp (get! "/acme/tasks")]
        (is (= 200 (:status resp)))
        (is (str/includes? (:body resp) "data-tenant=\"acme\""))
        (is (str/includes? (:body resp) "data-active=\"tasks\""))
        (is (str/includes? (:body resp) "<main>tasks</main>"))
        (is (= [[:tenant-mount "acme"] :tasks-mount] @events))))

    (testing "navigating to a sibling route with an extra path param keeps tenant middleware mounted"
      (let [res (navigate! "/acme/tasks/42")]
        (is (str/includes? (:body-html res) "data-tenant=\"acme\""))
        (is (str/includes? (:body-html res) "data-active=\"task\"")
            "shell still re-renders declaratively with the new route")
        (is (str/includes? (:body-html res) "<main>task-42</main>")
            "mounted middleware delegates (handler req) to the new route")
        (is (= [[:tenant-mount "acme"] :tasks-mount :tasks-unmount] @events)
            "tasks page unmounted, tenant middleware stayed mounted")
        (is (true? (deref pg-worker-int 1000 :timeout))
            "page's worker was interrupted on page unmount")
        (is (not (realized? mw-worker-int))
            "tenant middleware's worker is still running")
        (let [watched (set (subview/watched-sources app* "T"))]
          (is (contains? watched shared-feed)
              "tenant middleware's watch on shared-feed survived page unmount")
          (is (not (contains? watched page-feed))
              "page's own watch was torn down"))))

    (testing "navigating to another sibling route still keeps tenant middleware mounted"
      (let [res (navigate! "/acme/settings")]
        (is (str/includes? (:body-html res) "data-active=\"settings\""))
        (is (str/includes? (:body-html res) "<main>settings</main>"))
        (is (= [[:tenant-mount "acme"] :tasks-mount :tasks-unmount] @events))))

    (testing "changing the prefix path param (:tenant) remounts tenant middleware"
      (let [res (navigate! "/globex/settings")]
        (is (str/includes? (:body-html res) "data-tenant=\"globex\""))
        (is (str/includes? (:body-html res) "<main>settings</main>"))
        (is (= [[:tenant-mount "acme"]
                :tasks-mount
                :tasks-unmount
                [:tenant-unmount "acme"]
                [:tenant-mount "globex"]]
               @events))
        (is (= "acme" (deref mw-worker-int 1000 :timeout))
            "old tenant middleware's worker was interrupted on remount")))

    (testing "leaving the middleware's route group unmounts it"
      (let [res (navigate! "/login")]
        (is (str/includes? (:body-html res) "<main>login</main>"))
        (is (= [[:tenant-mount "acme"]
                :tasks-mount
                :tasks-unmount
                [:tenant-unmount "acme"]
                [:tenant-mount "globex"]
                [:tenant-unmount "globex"]]
               @events))
        (is (empty? (get-in @app* [:tabs "T" :mw-views])))))))

(deftest nested-render-middleware-and-short-circuit
  (testing "handler-level middleware stays mounted when route-level middleware remounts"
    (let [events                        (atom [])
          wrap-app                      (fn [handler]
                                          (fn [_req]
                                            (h/view {:mount   (fn [] (swap! events conj :app-mount) :app)
                                                     :render  (fn [_ req] [:div.app (handler req)])
                                                     :unmount (fn [_] (swap! events conj :app-unmount))})))
          wrap-tenant                   (fn [handler]
                                          (fn [req]
                                            (let [t (get-in req [:hyper/route :path-params :tenant])]
                                              (h/view {:mount   (fn [] (swap! events conj [:t-mount t]) t)
                                                       :render  (fn [_ req] [:div.t (handler req)])
                                                       :unmount (fn [v] (swap! events conj [:t-unmount v]))}))))
          routes                        [["/:tenant" {:render-middleware [wrap-tenant]}
                                          ["/home" {:name :home :get (fn [_] [:p "home"])}]]]
          {:keys [app* get! navigate!]} (nav-session routes :render-middleware [wrap-app])]
      (get! "/a/home")
      (navigate! "/b/home")
      (is (= [:app-mount [:t-mount "a"] [:t-unmount "a"] [:t-mount "b"]] @events))
      (server/cleanup-tab! app* "T")
      (is (= [:app-mount [:t-mount "a"] [:t-unmount "a"] [:t-mount "b"] [:t-unmount "b"] :app-unmount]
             @events)
          "disconnect unmounts innermost-first")))

  (testing "short-circuiting outer middleware unmounts previously-mounted inner middleware and page"
    (let [events (atom [])
          inner  (fn [handler]
                   (fn [_req]
                     (h/view {:mount   (fn [] (swap! events conj :inner-mount) :i)
                              :render  (fn [_ req] [:div (handler req)])
                              :unmount (fn [_] (swap! events conj :inner-unmount))})))
          page   (fn [_req]
                   (h/view {:mount   (fn [] (swap! events conj :page-mount) :p)
                            :render  (fn [_ _] [:p "ok"])
                            :unmount (fn [_] (swap! events conj :page-unmount))}))
          app    (atom (state/init-state))
          opts   {:app-state app :render-middleware [require-user inner]}]
      (ht/test-page page (assoc opts :cursors {:session {:user "alice"}}))
      (is (= [:inner-mount :page-mount] @events))
      (let [r (ht/test-page page (assoc opts :cursors {:session {:user nil}}))]
        (is (= 302 (:status r)))
        (is (= [:inner-mount :page-mount :page-unmount :inner-unmount] @events)))))

  (testing "throwing outer middleware keeps inner mounts and their watches alive for recovery"
    (let [events   (atom [])
          fail?    (atom false)
          src      (atom "v1")
          flaky-mw (fn [handler]
                     (fn [req]
                       (when @fail?
                         (throw (ex-info "transient mw error" {})))
                       (handler req)))
          page     (fn [_req]
                     (h/watch! src)
                     (h/view {:mount   (fn [] (swap! events conj :page-mount) :p)
                              :render  (fn [_ _] [:p "val=" @src])
                              :unmount (fn [_] (swap! events conj :page-unmount))}))
          app      (atom (state/init-state))
          opts     {:app-state app :render-middleware [flaky-mw]}]
      (is (str/includes? (:body-html (ht/test-page page opts)) "val=v1"))
      (is (= [:page-mount] @events))
      ;; Middleware throws on re-render — page stays mounted and keeps its watch.
      (reset! fail? true)
      (let [err-r (ht/test-page page opts)]
        (is (str/includes? (:body-html err-r) "Something went wrong"))
        (is (= [:page-mount] @events) "must not unmount inner page on middleware error")
        (is (some #{src} (:watches err-r)) "page watch must remain registered"))
      ;; Middleware recovers — same page mount renders with updated watched value.
      (reset! fail? false)
      (reset! src "v2")
      (is (str/includes? (:body-html (ht/test-page page opts)) "val=v2"))
      (is (= [:page-mount] @events) "page did not need to remount"))))

(deftest form-2-setup-actions-keep-their-ids
  (testing "an action made in form-2 setup and one made in the render fn keep
            distinct ids on later renders, when setup does not run"
    (let [ids  #(map second (re-seq #"hyperAction\(&apos;([^&]+)&apos;" %))
          app* (atom (assoc (state/init-state) :render-error render.error/minimal))]
      (state/get-or-create-tab! app* "S" "T")
      (doseq [[form page]
              {:form-2 (fn [_]
                         (let [setup-act (h/action nil)]
                           (fn [_] [:div [:button {:data-on:click setup-act}]
                                    [:button {:data-on:click (h/action nil)}]])))
               :form-3 (fn [_]
                         (h/view {:mount  (fn [] (h/action nil))
                                  :render (fn [setup-act _]
                                            [:div [:button {:data-on:click setup-act}]
                                             [:button {:data-on:click (h/action nil)}]])}))}]
        (testing (name form)
          (render/register-render-fn! app* "T" page)
          (let [first-ids (ids (:body-html (render/render-tab app* "S" "T")))]
            (is (= 2 (count (distinct first-ids))))
            (is (= first-ids (ids (:body-html (render/render-tab app* "S" "T")))))))))))
