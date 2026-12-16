(ns hyper.view-test
  "Views: a fn heading a hiccup vector, rendered as a region with its own
   form-1/2/3 lifecycle (see the Views section of hyper.subview)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [dev.onionpancakes.chassis.core :as c]
            [hyper.actions :as actions]
            [hyper.component]
            [hyper.component.bundle]
            [hyper.context :as context]
            [hyper.core :as h]
            [hyper.protocols :as proto]
            [hyper.render :as render]
            [hyper.render.error :as render.error]
            [hyper.state :as state]
            [hyper.subview :as subview]
            [hyper.test :as ht]))

;; A source that logs what is done to it, in order.
(deftype LoggedSource [value* log* watches*]
  clojure.lang.IDeref
  (deref [_] (swap! log* conj :deref) @value*)

  proto/Watchable
  (-add-watch [_ key callback]
    (swap! log* conj :watch)
    (swap! watches* assoc key callback))
  (-remove-watch [_ key]
    (swap! log* conj :unwatch)
    (swap! watches* dissoc key))
  (-dispose [_]
    (swap! log* conj :dispose)))

(defn- logged-source [v]
  (->LoggedSource (atom v) (atom []) (atom {})))

(defn- set-source! [^LoggedSource src v]
  (let [old @(.-value* src)]
    (reset! (.-value* src) v)
    (doseq [cb (vals @(.-watches* src))] (cb old v))))

(defn- log-of [^LoggedSource src] @(.-log* src))

(defn- live-tab
  "Tab T of session S rendering `page`, with a renderer attached that records
   the regions it is asked to re-render and counts full renders.  Returns
   `[app* partials* fulls*]`; nothing is rendered yet."
  [page]
  (let [app*      (atom (assoc (state/init-state) :render-error render.error/minimal))
        partials* (atom [])
        fulls*    (atom 0)]
    (state/get-or-create-tab! app* "S" "T")
    (render/register-render-fn! app* "T" page)
    (swap! app* assoc-in [:tabs "T" :renderer]
           {:trigger-render!  #(swap! fulls* inc)
            :trigger-partial! #(swap! partials* conj %)})
    [app* partials* fulls*]))

(defn- render!
  "Render tab T as the renderer does on a full render; returns the body HTML."
  [app*]
  (let [{:keys [registered-subview-ids body-html]} (render/render-tab app* "S" "T")
        {:keys [trigger-render! trigger-partial!]} (get-in @app* [:tabs "T" :renderer])]
    (subview/sweep-stale! app* "T" registered-subview-ids)
    (subview/setup-new-watches! app* "T" trigger-render! trigger-partial!)
    body-html))

(defn- view-ids
  "The ids of tab T's view instances, other than h/reactive regions'."
  [app*]
  (set (remove #(str/starts-with? % "r_") (keys (get-in @app* [:tabs "T" :views])))))

(defn- the-view-id [app*]
  (let [ids (view-ids app*)]
    (assert (= 1 (count ids)) (str "expected one view, got " ids))
    (first ids)))

;; ---------------------------------------------------------------------------
;; Forms
;; ---------------------------------------------------------------------------

(deftest form-1-view-renders-with-its-args
  (let [label (fn [{:keys [text]} & children]
                (into [:p text] children))
        html  (:body-html (ht/test-page (fn [_] [:div [label {:text "hi"} [:b "x"]]])))]
    (is (re-find #"<p id=\"v_[^\"]+\">hi<b>x</b></p>" html))))

(deftest form-2-view-runs-setup-once-and-renders-with-current-props
  (let [setups (atom 0)
        label  (fn [_props]
                 (swap! setups inc)
                 (fn [{:keys [text]}] [:p text]))
        [app*] (live-tab (fn [_] [:div [label {:text (str "n" @(h/tab-cursor :n 0))}]]))]
    (is (str/includes? (render! app*) ">n0</p>"))
    (swap! app* assoc-in [:tabs "T" :data :n] 1)
    (is (str/includes? (render! app*) ">n1</p>"))
    (is (= 1 @setups))))

(deftest form-3-view-mounts-renders-and-unmounts
  (let [events (atom [])
        res    (fn [{:keys [id]}]
                 (h/view {:mount   (fn [] (swap! events conj [:mount id]) (str "r" id))
                          :render  (fn [r {:keys [id]}] [:p r "/" id])
                          :unmount (fn [r] (swap! events conj [:unmount r]))}))
        [app*] (live-tab (fn [_] (when @(h/tab-cursor :show? true) [:div [res {:id 1}]])))]
    (is (str/includes? (render! app*) ">r1/1</p>"))
    (render! app*)
    (swap! app* assoc-in [:tabs "T" :data :show?] false)
    (render! app*)
    (is (= [[:mount 1] [:unmount "r1"]] @events))
    (is (empty? (view-ids app*)))))

;; ---------------------------------------------------------------------------
;; Deps (HYP-28)
;; ---------------------------------------------------------------------------

(defn- source-view
  "A form-2 view that makes a LoggedSource in setup and watches it.  Each
   source it makes is conj'd onto `made*`."
  [made*]
  (fn [_props]
    (let [src (logged-source 0)]
      (swap! made* conj src)
      (h/watch! src)
      (fn [{:keys [label]}] [:p label ":" @src]))))

(deftest a-view-watches-its-setup-source-before-reading-it
  (let [made                    (atom [])
        v                       (source-view made)
        [app* partials* fulls*] (live-tab (fn [_] [:div [v {:label "a"}]]))]
    (is (str/includes? (render! app*) ">a:0</p>"))
    (render! app*)
    (let [[src :as srcs] @made
          sid            (the-view-id app*)]
      (testing "the source is made once and watched before it is first read"
        (is (= 1 (count srcs)))
        (is (= [:watch :deref] (take 2 (log-of src)))))
      (testing "h/watch! in a view does not watch for the page"
        (is (not-any? #(str/starts-with? % "w_")
                      (keys (get-in @app* [:tabs "T" :subviews])))))
      (testing "a change re-renders the view alone"
        (reset! fulls* 0)
        (set-source! src 5)
        (is (= [sid] @partials*))
        (is (zero? @fulls*))
        (is (str/includes? (subview/partial-render app* "T" sid) ">a:5</p>"))))))

(deftest a-view-wired-by-the-http-render-is-watched-when-the-stream-connects
  (let [made    (atom [])
        v       (source-view made)
        app*    (atom (state/init-state))
        parts*  (atom [])
        handler (h/create-handler [["/" {:name :home :get (fn [_] [:div [v {:label "a"}]])}]]
                                  :app-state app*)]
    (handler {:request-method :get                         :uri "/" :query-string "tab-id=T"
              :headers        {"cookie" "hyper-session=S"}})
    (is (= [:deref] (log-of (first @made))))
    (swap! app* assoc-in [:tabs "T" :renderer] {:trigger-render!  (fn [])
                                                :trigger-partial! #(swap! parts* conj %)})
    (subview/setup-new-watches! app* "T" (fn []) #(swap! parts* conj %))
    (set-source! (first @made) 1)
    (is (= [(the-view-id app*)] @parts*))
    (is (= 1 (count @made)))))

(deftest a-key-change-remounts-the-view
  (let [made   (atom [])
        v      (source-view made)
        [app*] (live-tab (fn [_] [:div [v {:key @(h/tab-cursor :k 1) :label "a"}]]))]
    (render! app*)
    (let [sid1 (the-view-id app*)]
      (swap! app* assoc-in [:tabs "T" :data :k] 2)
      (render! app*)
      (let [[old new] @made]
        (is (= 2 (count @made)))
        (is (not= sid1 (the-view-id app*)))
        (testing "the old instance's source is unwatched and disposed"
          (is (= [:unwatch :dispose] (take-last 2 (log-of old)))))
        (is (= :watch (first (log-of new))))))))

(deftest removing-a-view-unwatches-its-sources
  (let [made   (atom [])
        v      (source-view made)
        [app*] (live-tab (fn [_] [:div (when @(h/tab-cursor :show? true) [v {:label "a"}])]))]
    (render! app*)
    (swap! app* assoc-in [:tabs "T" :data :show?] false)
    (render! app*)
    (is (= [:unwatch :dispose] (take-last 2 (log-of (first @made)))))
    (is (empty? (view-ids app*)))
    (is (empty? (get-in @app* [:tabs "T" :subview-watches])))))

(deftest a-parent-partial-render-remounts-a-view-whose-key-changed
  (let [made   (atom [])
        v      (source-view made)
        [app*] (live-tab (fn [_]
                           (let [k* (h/tab-cursor :k 1)]
                             [:div (h/reactive {:key :parent} [k*]
                                               [:section [v {:key @k* :label "a"}]])])))]
    (render! app*)
    (swap! app* assoc-in [:tabs "T" :data :k] 2)
    (is (str/includes? (subview/partial-render app* "T" "r_T_parent") ">a:0</p>"))
    (is (= 2 (count @made)))
    (is (= [:unwatch :dispose] (take-last 2 (log-of (first @made)))))
    (is (= 1 (count (view-ids app*))))))

;; ---------------------------------------------------------------------------
;; Identity across renders
;; ---------------------------------------------------------------------------

(deftest an-unrelated-render-keeps-the-instance
  (let [setups (atom 0)
        v      (fn [_] (swap! setups inc) (fn [_] [:p "v"]))
        [app*] (live-tab (fn [_]
                           [:div [:span @(h/tab-cursor :other 0)]
                            [v {}]
                            (when @(h/tab-cursor :extra? false) [:i "extra"])]))]
    (render! app*)
    (swap! app* assoc-in [:tabs "T" :data :other] 1)
    (render! app*)
    (swap! app* assoc-in [:tabs "T" :data :extra?] true)
    (render! app*)
    (is (= 1 @setups))))

(deftest unkeyed-views-are-numbered-per-scope
  (let [v    (fn [{:keys [n]}] [:p n])
        html (:body-html (ht/test-page
                           (fn [_]
                             [:div [v {:n 1}] [v {:n 2}]
                              (h/reactive {:key :r} [] [:div [v {:n 3}]])])))
        ids  (re-seq #"id=\"(v_[^\"]+)\"" html)]
    (is (= 3 (count (distinct (map second ids)))))))

(deftest duplicate-keys-in-a-scope-throw
  (let [v (fn [_] [:p])]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Duplicate region id"
                          (let [app* (atom (state/init-state))]
                            (state/get-or-create-tab! app* "S" "T")
                            (binding [context/*request*                {:hyper/session-id "S"
                                                                        :hyper/tab-id     "T"
                                                                        :hyper/app-state  app*}
                                      context/*action-idx*             (atom 0)
                                      context/*region*                 (context/root-region)
                                      context/*rendered-actions*       (atom {})
                                      context/*registered-subview-ids* (atom #{})]
                              (subview/realize [:div [v {:key 1}] [v {:key 1}]])))))))

(deftest a-page-remount-remounts-its-views
  (let [setups (atom 0)
        v      (fn [_] (swap! setups inc) (fn [_] [:p "v"]))
        page   (fn [_] [:div [v {}]])
        [app*] (live-tab page)]
    (render! app*)
    (testing "a path-param change"
      (swap! app* assoc-in [:tabs "T" :route :path-params] {:id "2"})
      (render! app*)
      (is (= 2 @setups)))
    (testing "another page that draws the same view"
      (render/register-render-fn! app* "T" (fn [_] [:div [v {}]]))
      (render! app*)
      (is (= 3 @setups)))))

(deftest a-failed-render-leaves-no-instance-behind
  (let [events (atom [])
        v      (fn [_]
                 (h/view {:mount   (fn [] (swap! events conj :mount))
                          :render  (fn [_ _] [:p "v"])
                          :unmount (fn [_] (swap! events conj :unmount))}))
        [app*] (live-tab (fn [_]
                           (case @(h/tab-cursor :mode :fail)
                             :fail [:div [v {}] (fn [] (throw (ex-info "boom" {})))]
                             :none [:div])))]
    (render! app*)
    (is (= [:mount] @events))
    (swap! app* assoc-in [:tabs "T" :data :mode] :none)
    (render! app*)
    (is (= [:mount :unmount] @events))
    (is (empty? (view-ids app*)))))

;; ---------------------------------------------------------------------------
;; Args drawn by the enclosing scope
;; ---------------------------------------------------------------------------

(deftest an-action-passed-as-a-prop-survives-the-views-partial-render
  (let [made   (atom [])
        clicks (atom 0)
        btn    (fn [_]
                 (let [src (logged-source 0)]
                   (swap! made conj src)
                   (h/watch! src)
                   (fn [{:keys [on-click]}]
                     [:button {:data-on:click on-click} @src])))
        [app*] (live-tab (fn [_] [:div [btn {:on-click (h/action (swap! clicks inc))}]]))]
    (render! app*)
    (let [sid       (the-view-id app*)
          _         (set-source! (first @made) 1)
          html      (subview/partial-render app* "T" sid)
          version   (second (re-find #"data-hyper-render-version=\"([^\"]+)\"" html))
          action-id (second (re-find #"hyperAction\(&apos;([^&]+)&apos;" html))
          action    (actions/find-rendered-action app* "T" sid (parse-long version) action-id)]
      (is (some? action-id))
      (is (some? action))
      ((:fn action) {})
      (is (= 1 @clicks)))))

(deftest a-view-whose-args-hold-drawn-regions-renders-the-page-on-change
  (let [made                    (atom [])
        wrap                    (fn [_ & _children]
                                  (let [src (logged-source 0)]
                                    (swap! made conj src)
                                    (h/watch! src)
                                    (fn [_ & children] (into [:div @src] children))))
        [app* partials* fulls*] (live-tab
                                  (fn [_]
                                    (let [c* (h/tab-cursor :c 0)]
                                      [:div
                                       [wrap {}
                                        (for [i (range 2)]
                                          (h/reactive {:key i} [c*] [:span i "-" @c*]))]])))]
    (render! app*)
    (let [sid (the-view-id app*)]
      (set-source! (first @made) 1)
      (is (= [sid] @partials*))
      (testing "the view's partial render asks for a full render instead"
        (is (nil? (subview/partial-render app* "T" sid)))
        (is (= 1 @fulls*)))
      (testing "the regions in its args are kept and stay live"
        (is (str/includes? (render! app*) "1-0"))
        (is (= 2 (count (filter #(str/starts-with? % "r_")
                                (keys (get-in @app* [:tabs "T" :subviews]))))))))))

;; ---------------------------------------------------------------------------
;; Plain fns
;; ---------------------------------------------------------------------------

(deftest a-plain-fn-is-called-with-the-vector-args
  (let [f    (context/mark-plain-fn! (fn [a b] [:p a b]))
        html (:body-html (ht/test-page (fn [_] [:div [f "x" "y"]])))]
    (is (= "<div><p>xy</p></div>" html))))

(deftest outside-a-render-a-fn-headed-vector-is-a-chassis-fragment
  (let [tree [(fn [] [:p "x"]) "y"]]
    (is (= (c/html tree) (c/html (subview/realize tree))))))

;; ---------------------------------------------------------------------------
;; Review follow-ups
;; ---------------------------------------------------------------------------

(defn- page-paths [app*]
  (get-in @app* [:tabs "T" :page-cursor-paths]))

(deftest a-views-watched-cursor-is-not-a-page-dep
  (doseq [[label v] {"form-2" (fn [_]
                                (let [x* (h/tab-cursor :x 0)]
                                  (h/watch! x*)
                                  (fn [_] [:p "x" @x*])))
                     "form-1" (fn [_]
                                (let [x* (h/tab-cursor :x 0)]
                                  (h/watch! x*)
                                  [:p "x" @x*]))}]
    (testing label
      (let [[app* partials*] (live-tab (fn [_] [:div [v {}]]))]
        (render! app*)
        (is (not (contains? (page-paths app*) [:tabs "T" :data :x])) "mounting")
        (render! app*)
        (is (not (contains? (page-paths app*) [:tabs "T" :data :x])) "rendering again")
        (reset! partials* [])
        (swap! app* assoc-in [:tabs "T" :data :x] 1)
        (is (= [(the-view-id app*)] @partials*))))))

(deftest a-roots-own-id-is-the-regions-id
  (let [made             (atom [])
        v                (fn [_]
                           (let [src (logged-source 0)]
                             (swap! made conj src)
                             (h/watch! src)
                             (fn [_] [:input {:id "email" :value @src}])))
        [app* partials*] (live-tab (fn [_] [:div [v {}]]))
        html             (render! app*)
        sid              (the-view-id app*)]
    (is (str/includes? html "<div><input id=\"email\" value=\"0\"></div>"))
    (testing "the region is registered under the element's id"
      (is (= sid (get-in @app* [:tabs "T" :subviews "email" :instance-id]))))
    (testing "the watches attached at mount are handed to the region"
      (is (= #{"email"} (set (keys (get-in @app* [:tabs "T" :subview-watches]))))))
    (testing "a change re-renders the region"
      (set-source! (first @made) 1)
      (is (= ["email"] @partials*))
      (is (re-find #"^<input [^>]*id=\"email\"[^>]*value=\"1\""
                   (subview/partial-render app* "T" "email"))))))

(deftest a-region-passed-in-props-makes-the-view-render-the-page
  (let [made                     (atom [])
        card                     (fn [_]
                                   (let [src (logged-source 0)]
                                     (swap! made conj src)
                                     (h/watch! src)
                                     (fn [{:keys [header]}] [:div header @src])))
        [app* _partials* fulls*] (live-tab
                                   (fn [_]
                                     (let [t* (h/tab-cursor :t "a")]
                                       [:div [card {:header (h/reactive {:key :h} [t*] [:b @t*])}]])))]
    (render! app*)
    (is (nil? (subview/partial-render app* "T" (the-view-id app*))))
    (is (= 1 @fulls*))))

(deftest actions-made-in-setup-keep-their-ids
  (let [ids    #(map second (re-seq #"hyperAction\(&apos;([^&]+)&apos;" %))
        v      (fn [_]
                 (let [setup-act (h/action nil)]
                   (fn [_] [:div [:button {:data-on:click setup-act}]
                            [:button {:data-on:click (h/action nil)}]])))
        [app*] (live-tab (fn [_] [:div [v {}]]))
        first  (ids (render! app*))
        again  (ids (render! app*))]
    (is (= 2 (count (distinct first))))
    (is (= first again))
    (is (= first (ids (subview/partial-render app* "T" (the-view-id app*)))))))

(deftest a-nested-view-keeps-its-instance-across-its-parents-partial
  (let [setups (atom 0)
        made   (atom [])
        inner  (fn [_] (swap! setups inc) (fn [{:keys [n]}] [:i n]))
        outer  (fn [_]
                 (let [src (logged-source 0)]
                   (swap! made conj src)
                   (h/watch! src)
                   (fn [_] [:section [inner {:n @src}]])))
        [app*] (live-tab (fn [_] [:div [outer {}]]))]
    (render! app*)
    (let [outer-id (some (fn [[sid e]] (when (identical? outer (:source-fn e)) sid))
                         (get-in @app* [:tabs "T" :views]))
          _        (set-source! (first @made) 7)
          html     (subview/partial-render app* "T" outer-id)]
      (is (str/includes? html "<i"))
      (is (str/includes? html ">7</i>"))
      (is (= 1 @setups))
      (is (= 2 (count (view-ids app*)))))))

(deftest h-watch-in-a-lazy-part-of-a-view-body-is-a-view-dep
  (let [src              (logged-source 0)
        v                (fn [_] [:ul (for [i (range 1)] (do (h/watch! src) [:li i @src]))])
        [app* partials*] (live-tab (fn [_] [:div [v {}]]))]
    (render! app*)
    (is (not-any? #(str/starts-with? % "w_") (keys (get-in @app* [:tabs "T" :subviews]))))
    (set-source! src 1)
    (is (= [(the-view-id app*)] @partials*))))

(deftest a-defc-component-in-a-vector-is-called
  (with-redefs-fn {#'hyper.component/registry*            (atom {})
                   #'hyper.component.bundle/bundle-cache* (atom {})}
    (fn []
      (let [widget-var (binding [*ns* (the-ns 'hyper.view-test)]
                         (eval '(hyper.component/defc view-test-widget
                                  [{:keys [label]}]
                                  (render [:span label]))))]
        (try
          (let [widget @widget-var
                html   (:body-html (ht/test-page (fn [_] [:div [widget {:label "hi"} [:b "c"]]])))]
            (is (= (c/html [:div (widget {:label "hi"} [:b "c"])]) html))
            (is (not (str/includes? html "v_"))))
          (finally
            (ns-unmap 'hyper.view-test 'view-test-widget)))))))

(deftest a-worker-spawned-in-a-view-stops-when-it-unmounts
  (let [started (promise)
        stopped (promise)
        v       (fn [_]
                  (h/spawn! (fn []
                              (deliver started true)
                              (try (Thread/sleep 60000)
                                   (catch InterruptedException _ (deliver stopped true)))))
                  (fn [_] [:p "v"]))
        [app*]  (live-tab (fn [_] [:div (when @(h/tab-cursor :show? true) [v {}])]))]
    (render! app*)
    (is (deref started 2000 false))
    (render! app*)
    (is (not (realized? stopped)) "it keeps running while the view is drawn")
    (swap! app* assoc-in [:tabs "T" :data :show?] false)
    (render! app*)
    (is (deref stopped 2000 false))))

;; ---------------------------------------------------------------------------
;; h/reactive as a view
;; ---------------------------------------------------------------------------

#_{:clj-kondo/ignore [:hyper.purity/effect-in-render]}
(deftest h-watch-in-a-reactive-body-is-a-region-dep
  (let [src                     (logged-source 0)
        [app* partials* fulls*] (live-tab (fn [_]
                                            [:div (h/reactive {:key :r} []
                                                              (h/watch! src)
                                                              [:p @src])]))]
    (render! app*)
    (is (not-any? #(str/starts-with? % "w_") (keys (get-in @app* [:tabs "T" :subviews]))))
    (set-source! src 1)
    (is (= ["r_T_r"] @partials*))
    (is (zero? @fulls*))))

(deftest a-keyed-regions-root-id-is-kept
  (let [html (:body-html (ht/test-page
                           (fn [_] [:div (h/reactive {:key :k} [] [:p {:id "mine"} "x"])])))]
    (is (= "<div><p id=\"mine\">x</p></div>" html))))

#_{:clj-kondo/ignore [:hyper.purity/effect-in-render]}
(deftest a-worker-spawned-in-a-reactive-body-stops-with-the-region
  (let [started (promise)
        stopped (promise)
        [app*]  (live-tab (fn [_]
                            [:div (when @(h/tab-cursor :show? true)
                                    (h/reactive {:key :r} []
                                                (h/spawn! (fn []
                                                            (deliver started true)
                                                            (try (Thread/sleep 60000)
                                                                 (catch InterruptedException _
                                                                   (deliver stopped true)))))
                                                [:p "r"]))]))]
    (render! app*)
    ;; A worker stopped before its thread runs never calls its fn, so wait for it.
    (is (deref started 2000 false))
    (is (not (realized? stopped)))
    (swap! app* assoc-in [:tabs "T" :data :show?] false)
    (render! app*)
    (is (deref stopped 2000 false))))
