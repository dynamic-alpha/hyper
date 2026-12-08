(ns hyper.cursor-tracking-test
  "Tests for per-path cursor tracking in `watch/setup-watchers!`:
   invariants that must never break (no stale renders), plus cases where
   coarse blob diffing over-renders (h/reactive / h/async with Hyper cursors,
   unread cursor writes)."
  (:require [clojure.test :refer [deftest is testing]]
            [hyper.core :as h]
            [hyper.render :as render]
            [hyper.server :as server]
            [hyper.state :as state]
            [hyper.subview :as subview]
            [hyper.watch :as watch]))

(defn- setup-tab
  "Create a tab with `routes` (or a single page handler), wire watchers and
   subviews, perform the initial render, and return a test harness map.
   With `:connect-after-render? true` the initial render runs as an HTTP
   render, before the renderer and watchers are attached."
  [page-or-routes & {:keys [head render-middleware connect-after-render?]}]
  (let [app*     (atom (state/init-state))
        routes   (if (fn? page-or-routes)
                   [["/" {:name :home :get page-or-routes}]]
                   page-or-routes)
        _        (h/create-handler routes
                                   :app-state app*
                                   :head head
                                   :render-middleware render-middleware)
        tab-id   "T"
        sess-id  "S"
        fulls    (atom 0)
        partials (atom [])
        trig!    #(swap! fulls inc)
        part!    #(swap! partials conj %)
        route-0  (let [[path data] (first (:routes @app*))]
                   {:name (:name data) :path path :path-params {} :query-params {}})]
    (state/get-or-create-tab! app* sess-id tab-id)
    (state/set-tab-route! app* tab-id route-0)
    (render/register-render-fn! app* tab-id (:get (second (first (:routes @app*)))))
    (let [connect!  (fn []
                      (swap! app* assoc-in [:tabs tab-id :renderer]
                             {:trigger-render!  trig!
                              :trigger-partial! part!})
                      (watch/setup-watchers! app* tab-id trig! (fn [])))
          rerender! (fn []
                      (let [sid (get-in @app* [:tabs tab-id :session-id])
                            res (render/render-tab app* sid tab-id)]
                        (subview/sweep-stale! app* tab-id (:registered-subview-ids res))
                        (subview/setup-new-watches! app* tab-id trig! part!)
                        res))]
      (if connect-after-render?
        (do (render/render-tab app* sess-id tab-id)
            (connect!))
        (do (connect!)
            (rerender!)))
      (reset! fulls 0)
      (reset! partials [])
      {:app*      app*
       :tab-id    tab-id
       :sess-id   sess-id
       :fulls     fulls
       :partials  partials
       :rerender! rerender!
       :cleanup!  #(server/cleanup-tab! app* tab-id)})))

;; ---------------------------------------------------------------------------
;; Invariants: never miss a render for cursors the rendered output depends on
;; ---------------------------------------------------------------------------

(deftest invariant-untracked-cursor-in-reactive-triggers-full-render
  (testing "a cursor read inside h/reactive without being in :deps still triggers a full render"
    (let [{:keys [app* tab-id fulls cleanup!]}
          (setup-tab
            (fn [_]
              (let [mode*  (h/tab-cursor :mode :a)
                    extra* (h/tab-cursor :extra "v1")]
                [:div
                 (h/reactive {:key :box} [mode*]
                             [:p (name @mode*) " " @extra*])])))]
      (try
        (swap! app* assoc-in [:tabs tab-id :data :extra] "v2")
        (is (= 1 @fulls) "untracked cursor read inside h/reactive must trigger full render")
        (finally (cleanup!)))))

  (testing "an untracked cursor revealed only during a partial render triggers a full render on later writes"
    (let [{:keys [app* tab-id fulls partials cleanup!]}
          (setup-tab
            (fn [_]
              (let [mode*  (h/tab-cursor :mode :a)
                    extra* (h/tab-cursor :extra "v1")]
                [:div
                 (h/reactive {:key :box} [mode*]
                             (if (= @mode* :b)
                               [:p "b:" @extra*]
                               [:p "a"]))])))]
      (try
        ;; Flip mode* to :b and run ONLY a partial render of :box (not a full render).
        (swap! app* assoc-in [:tabs tab-id :data :mode] :b)
        (is (some #{"r_T_box"} @partials))
        (reset! fulls 0)
        (let [html (subview/partial-render app* tab-id "r_T_box")]
          (is (some? html)))
        ;; Now extra* was deref'd during the partial render — mutating it must trigger a full render.
        (swap! app* assoc-in [:tabs tab-id :data :extra] "v2")
        (is (= 1 @fulls) "untracked cursor revealed on partial render must trigger full render")
        (finally (cleanup!))))))

(deftest invariant-parent-and-child-path-overlaps
  (testing "reading a parent cursor path triggers full render when a nested child path is written"
    (let [{:keys [app* tab-id fulls cleanup!]}
          (setup-tab
            (fn [_]
              (let [user* (h/tab-cursor :user {:name "Alice"})]
                [:p (:name @user*)])))]
      (try
        (swap! app* assoc-in [:tabs tab-id :data :user :name] "Bob")
        (is (= 1 @fulls))
        (finally (cleanup!)))))

  (testing "reading a child cursor path triggers full render when the parent map is replaced"
    (let [{:keys [app* tab-id fulls cleanup!]}
          (setup-tab
            (fn [_]
              (let [name* (h/tab-cursor [:user :name] "Alice")]
                [:p @name*])))]
      (try
        (swap! app* assoc-in [:tabs tab-id :data :user] {:name "Bob"})
        (is (= 1 @fulls))
        (finally (cleanup!)))))

  (testing "a cursor read both at page level and inside h/reactive still triggers a full render"
    (let [{:keys [app* tab-id fulls cleanup!]}
          (setup-tab
            (fn [_]
              (let [n* (h/tab-cursor :n 0)]
                [:div
                 [:span "page=" @n*]
                 (h/reactive {:key :box} [n*] [:span "box=" @n*])])))]
      (try
        (swap! app* assoc-in [:tabs tab-id :data :n] 1)
        (is (= 1 @fulls))
        (finally (cleanup!))))))

(deftest invariant-lazy-hiccup-title-head-and-middleware
  (testing "cursor read inside lazy for triggers full render"
    (let [{:keys [app* tab-id fulls cleanup!]}
          (setup-tab
            (fn [_]
              [:ul (for [i (range 2)]
                     [:li i ":" @(h/tab-cursor :label "x")])]))]
      (try
        (swap! app* assoc-in [:tabs tab-id :data :label] "y")
        (is (= 1 @fulls))
        (finally (cleanup!)))))

  (testing "cursor read inside route :title triggers full render"
    (let [{:keys [app* tab-id fulls cleanup!]}
          (setup-tab
            [["/" {:name  :home
                   :title (fn [_] (str "Title: " @(h/tab-cursor :t "a")))
                   :get   (fn [_] [:div "ok"])}]])]
      (try
        (swap! app* assoc-in [:tabs tab-id :data :t] "b")
        (is (= 1 @fulls))
        (finally (cleanup!)))))

  (testing "cursor read inside :head fn triggers full render"
    (let [{:keys [app* tab-id fulls cleanup!]}
          (setup-tab (fn [_] [:div "ok"])
                     :head (fn [_] [:meta {:name "theme" :content @(h/tab-cursor :theme "light")}]))]
      (try
        (swap! app* assoc-in [:tabs tab-id :data :theme] "dark")
        (is (= 1 @fulls))
        (finally (cleanup!)))))

  (testing "cursor read in a lazy :head node (evaluated while writing HTML) triggers full render"
    (let [{:keys [app* tab-id fulls cleanup!]}
          (setup-tab (fn [_] [:div "ok"])
                     :head (fn [_] [:meta {:name    "theme"
                                           :content (fn [] @(h/tab-cursor :theme "light"))}]))]
      (try
        (swap! app* assoc-in [:tabs tab-id :data :theme] "dark")
        (is (= 1 @fulls))
        (finally (cleanup!)))))

  (testing "cursor read inside :render-middleware triggers full render"
    (let [mw (fn [handler]
               (fn [req]
                 [:div {:data-role @(h/tab-cursor :role "guest")}
                  (handler req)]))
          {:keys [app* tab-id fulls cleanup!]}
          (setup-tab (fn [_] [:p "body"]) :render-middleware [mw])]
      (try
        (swap! app* assoc-in [:tabs tab-id :data :role] "admin")
        (is (= 1 @fulls))
        (finally (cleanup!))))))

(deftest invariant-conditional-page-read
  (testing "a cursor only read after a condition flips becomes tracked after re-render"
    (let [{:keys [app* tab-id fulls rerender! cleanup!]}
          (setup-tab
            (fn [_]
              [:div
               (when @(h/tab-cursor :show? false)
                 [:p @(h/tab-cursor :details "init")])]))]
      (try
        (swap! app* assoc-in [:tabs tab-id :data :show?] true)
        (is (= 1 @fulls))
        (rerender!)
        (reset! fulls 0)
        (swap! app* assoc-in [:tabs tab-id :data :details] "updated")
        (is (= 1 @fulls))
        (finally (cleanup!))))))

(deftest invariant-session-rotation-tracks-new-session
  (testing "session rotation triggers full render and tracks session cursors under the new session id"
    (let [{:keys [app* sess-id fulls rerender! cleanup!]}
          (setup-tab
            (fn [_]
              [:p "user=" @(h/session-cursor :user "alice")]))]
      (try
        (let [{:keys [new-id]} (server/rotate-session! app* sess-id)]
          (is (= 1 @fulls) "rotating session must trigger full render")
          (rerender!)
          (reset! fulls 0)
          (swap! app* assoc-in [:sessions new-id :data :user] "bob")
          (is (= 1 @fulls) "writes to rotated session's cursor must trigger full render"))
        (finally (cleanup!))))))

(deftest invariant-unrendered-tab-fallback
  (testing "a tab with setup-watchers! but no prior render-tab still triggers on cursor writes"
    (let [app*  (atom (state/init-state))
          fulls (atom 0)]
      (state/get-or-create-tab! app* "S" "T")
      (watch/setup-watchers! app* "T" #(swap! fulls inc))
      (swap! app* assoc-in [:tabs "T" :data :x] 1)
      (is (= 1 @fulls))
      (watch/remove-watchers! app* "T"))))

;; ---------------------------------------------------------------------------
;; Per-path tracking: avoid redundant full renders
;; ---------------------------------------------------------------------------

(deftest reactive-with-hyper-cursors-triggers-partial-only
  (testing "tab-cursor, session-cursor, and global-cursor deps in h/reactive trigger only partial renders"
    (let [{:keys [app* tab-id sess-id fulls partials cleanup!]}
          (setup-tab
            (fn [_]
              (let [t* (h/tab-cursor :t 0)
                    s* (h/session-cursor :s 0)
                    g* (h/global-cursor :g 0)]
                [:div
                 (h/reactive {:key :rt} [t*] [:span @t*])
                 (h/reactive {:key :rs} [s*] [:span @s*])
                 (h/reactive {:key :rg} [g*] [:span @g*])])))]
      (try
        (swap! app* assoc-in [:tabs tab-id :data :t] 1)
        (is (= 0 @fulls) "tab-cursor used only inside h/reactive should not trigger full render")
        (is (= ["r_T_rt"] @partials))

        (reset! partials [])
        (swap! app* assoc-in [:sessions sess-id :data :s] 1)
        (is (= 0 @fulls) "session-cursor used only inside h/reactive should not trigger full render")
        (is (= ["r_T_rs"] @partials))

        (reset! partials [])
        (swap! app* assoc-in [:global :g] 1)
        (is (= 0 @fulls) "global-cursor used only inside h/reactive should not trigger full render")
        (is (= ["r_T_rg"] @partials))
        (finally (cleanup!))))))

(deftest nested-reactive-and-child-path-of-region-dep-trigger-partial-only
  (testing "inner h/reactive reading outer h/reactive's cursor dep does not trigger full render"
    (let [{:keys [app* tab-id fulls partials cleanup!]}
          (setup-tab
            (fn [_]
              (let [outer* (h/tab-cursor :outer "a")
                    inner* (h/tab-cursor :inner 0)]
                (h/reactive {:key :outer} [outer*]
                            [:div
                             (h/reactive {:key :inner} [inner*]
                                         [:span @outer* ":" @inner*])]))))]
      (try
        (swap! app* assoc-in [:tabs tab-id :data :outer] "b")
        (is (= 0 @fulls) "outer* is covered by enclosing h/reactive")
        (is (= ["r_T_outer"] @partials))
        (finally (cleanup!)))))

  (testing "reading a child path of a region's cursor dep does not trigger full render"
    (let [{:keys [app* tab-id fulls partials cleanup!]}
          (setup-tab
            (fn [_]
              (let [user* (h/tab-cursor :user {:name "Alice"})]
                [:div
                 (h/reactive {:key :profile} [user*]
                             [:span @(h/tab-cursor [:user :name])])])))]
      (try
        (swap! app* assoc-in [:tabs tab-id :data :user :name] "Bob")
        (is (= 0 @fulls) "[:user :name] is covered by region dep [:user]")
        (is (= ["r_T_profile"] @partials))
        (finally (cleanup!))))))

(deftest deferred-cursor-reads-in-a-region-trigger-partial-only
  (doseq [[label body]
          [["a lazy :class"
            (fn [sel*] [:ul (for [x [:a :b]] [:li {:class (for [_ [1]] (when (= @sel* x) "on"))} (name x)])])]
           ["a fn in a :style map"
            (fn [sel*] [:div {:style {:width (fn [] (str (count (name @sel*)) "px"))}}])]
           ["a cursor as a child"
            (fn [sel*] [:span sel*])]
           ["a fn child"
            (fn [sel*] [:div (fn [] [:span (name @sel*)])])]]]
    (testing (str "a cursor read in " label " is covered by the region")
      (let [{:keys [app* tab-id fulls partials cleanup!]}
            (setup-tab
              (fn [_]
                (let [sel* (h/tab-cursor :sel :a)]
                  [:main (h/reactive {:key :r} [sel*] (body sel*))])))]
        (try
          (swap! app* assoc-in [:tabs tab-id :data :sel] :b)
          (is (= 0 @fulls))
          (is (= ["r_T_r"] @partials))
          (finally (cleanup!)))))))

(deftest async-with-tab-cursor-dep-triggers-partial-only
  (testing "mutating a tab-cursor used only as an h/async dep triggers only a partial render"
    (let [{:keys [app* tab-id fulls partials cleanup!]}
          (setup-tab
            (fn [_]
              (let [q* (h/tab-cursor :q "init")]
                [:div
                 (h/async {:key :search} [q*]
                          (str "res:" @q*)
                          {:keys [status result]}
                          [:span (name status) ":" result])])))]
      (try
        ;; Let initial fetch settle.
        (Thread/sleep 50)
        (reset! fulls 0)
        (reset! partials [])
        (swap! app* assoc-in [:tabs tab-id :data :q] "next")
        (is (= 0 @fulls) "tab-cursor used only as h/async dep should not trigger full render")
        (is (some #{"async_T_search"} @partials))
        (finally (cleanup!))))))

(defn- async-settled?
  "Wait up to 2s for every h/async cell in `tab-id` to be :ready."
  [app* tab-id]
  (let [deadline (+ (System/currentTimeMillis) 2000)]
    (loop []
      (let [cells (keep :cell (vals (get-in @app* [:tabs tab-id :async])))]
        (cond
          (and (seq cells) (every? #(= :ready (:status @%)) cells)) true
          (> (System/currentTimeMillis) deadline)                   false
          :else                                                    (do (Thread/sleep 5) (recur)))))))

(deftest async-dep-written-during-first-sse-render-triggers-partial
  (testing "a write to an h/async dep during the first SSE render enqueues a partial"
    (let [renders (atom 0)
          write!  (atom (fn []))
          {:keys [app* tab-id fulls partials rerender! cleanup!]}
          (setup-tab
            (fn [_]
              (let [q* (h/tab-cursor :q "init")]
                (when (= 2 (swap! renders inc))
                  @(future (@write!)))
                [:div
                 (h/async {:key :search} [q*]
                          (str "res:" @q*)
                          {:keys [status result]}
                          [:span (name status) ":" result])]))
            :connect-after-render? true)]
      (try
        ;; Wait for the HTTP render's fetch to land.  If it landed during the
        ;; SSE render instead, the cell change alone would fire the partial
        ;; and the test would pass without the dep write being caught.
        (is (async-settled? app* tab-id) "initial fetch settled")
        (reset! write! #(swap! app* assoc-in [:tabs tab-id :data :q] "next"))
        (rerender!)
        (is (= 0 @fulls))
        (is (some #{"async_T_search"} @partials))
        (finally (cleanup!))))))

(deftest unread-cursor-write-triggers-zero-full-renders
  (testing "writing a cursor that nothing in the rendered page deref'd triggers no full render"
    (let [{:keys [app* tab-id fulls cleanup!]}
          (setup-tab
            (fn [_]
              [:div "shown=" @(h/tab-cursor :shown 0)]))]
      (try
        (swap! app* assoc-in [:tabs tab-id :data :unread] "ignored")
        (is (= 0 @fulls) "writing an unread tab cursor should not trigger a full render")
        (swap! app* assoc-in [:tabs tab-id :data :shown] 1)
        (is (= 1 @fulls) "writing a read tab cursor still triggers a full render")
        (finally (cleanup!))))))

;; ---------------------------------------------------------------------------
;; Writes that land while a render runs, to a page cursor path it newly reads
;; ---------------------------------------------------------------------------
;; The watcher filters by the :page-cursor-paths the previous render
;; committed, so a path read for the first time is not watched until the
;; render commits it.  `watch/catch-up-page-paths!` covers that window.

(defn- mid-render-write-page
  "A page that reads :a always and :b from its second render on (or always,
   with `b-from-start?`).  During its second render, before reading :b, it
   runs `@write!` on another thread and waits for it, so the write lands
   after the render's snapshot."
  [renders write! b-from-start?]
  (fn [_]
    (let [a* (h/tab-cursor :a 0)
          b* (h/tab-cursor :b "init")
          n  (swap! renders inc)]
      (when (= n 2) @(future (@write!)))
      [:div (str @a*)
       (when (or b-from-start? (>= n 2)) [:span @b*])])))

(deftest write-to-newly-read-page-path-during-render-triggers-full-render
  (testing "a path first read in this render, written while it runs"
    (let [renders (atom 0)
          write!  (atom (fn []))
          {:keys [app* tab-id fulls rerender! cleanup!]}
          (setup-tab (mid-render-write-page renders write! false))]
      (try
        (reset! write! #(swap! app* assoc-in [:tabs tab-id :data :b] "next"))
        (rerender!)
        (is (= 1 @fulls) "the missed write re-renders the page once")
        (finally (cleanup!)))))

  (testing "a path already tracked is caught by the watcher alone, not twice"
    (let [renders (atom 0)
          write!  (atom (fn []))
          {:keys [app* tab-id fulls rerender! cleanup!]}
          (setup-tab (mid-render-write-page renders write! true))]
      (try
        (reset! write! #(swap! app* assoc-in [:tabs tab-id :data :b] "next"))
        (rerender!)
        (is (= 1 @fulls))
        (finally (cleanup!)))))

  (testing "a newly read path with a default value and no concurrent write"
    (let [renders (atom 0)
          {:keys [fulls rerender! cleanup!]}
          (setup-tab (mid-render-write-page renders (atom (fn [])) false))]
      (try
        (rerender!)
        (is (= 0 @fulls))
        (finally (cleanup!)))))

  (testing "a defaulted cursor created for the first time, with no concurrent write"
    (let [renders (atom 0)
          {:keys [fulls rerender! cleanup!]}
          (setup-tab (fn [_]
                       [:div (when (>= (swap! renders inc) 2)
                               @(h/tab-cursor :d "default"))]))]
      (try
        (rerender!)
        (is (= 0 @fulls))
        (finally (cleanup!)))))

  (testing "a render that writes the value it read"
    (let [renders (atom 0)
          {:keys [fulls rerender! cleanup!]}
          (setup-tab (fn [_]
                       (let [b* (h/tab-cursor :b "init")]
                         (when (>= (swap! renders inc) 2)
                           (reset! b* @b*))
                         [:div (when (>= @renders 2) @b*)])))]
      (try
        (rerender!)
        (is (= 0 @fulls))
        (finally (cleanup!))))))

(deftest write-to-newly-read-page-path-during-partial-render-triggers-full-render
  (testing "a region reads a non-dep cursor for the first time in a partial render, written while it runs"
    (let [write! (atom nil)
          {:keys [app* tab-id fulls partials cleanup!]}
          (setup-tab
            (fn [_]
              (let [a* (h/tab-cursor :a 0)
                    c* (h/tab-cursor :c "init")]
                [:div
                 (h/reactive {:key :r} [a*]
                             [:span (str @a*)
                              (when (= 1 @a*)
                                ;; Partial renders read live state, so the
                                ;; write must land after the read to be missed.
                                (let [c @c*]
                                  (when-let [w @write!] @(future (w)))
                                  c))])])))]
      (try
        (swap! app* assoc-in [:tabs tab-id :data :a] 1)
        (is (= ["r_T_r"] @partials) "the dep write queued a partial")
        (reset! write! #(swap! app* assoc-in [:tabs tab-id :data :c] "next"))
        (subview/partial-render app* tab-id "r_T_r")
        (is (= 1 @fulls) "the missed write re-renders the page once")
        (finally (cleanup!))))))

(deftest partial-render-creating-a-defaulted-page-cursor-does-not-full-render
  (testing "a region creates a defaulted non-dep cursor in a partial render, with no concurrent write"
    (let [{:keys [app* tab-id fulls cleanup!]}
          (setup-tab
            (fn [_]
              (let [a* (h/tab-cursor :a 0)]
                [:div
                 (h/reactive {:key :r} [a*]
                             [:span (str @a*)
                              (when (= 1 @a*) @(h/tab-cursor :d "default"))])])))]
      (try
        (swap! app* assoc-in [:tabs tab-id :data :a] 1)
        (subview/partial-render app* tab-id "r_T_r")
        (is (= 0 @fulls))
        (finally (cleanup!))))))

;; ---------------------------------------------------------------------------
;; Route :watches
;; ---------------------------------------------------------------------------

(deftest route-watch-catches-write-during-render-that-registers-it
  (testing "navigating to a route with :watches: a write to the source after
            the page read it, before the watch is registered, re-renders"
    (let [src    (atom "init")
          write? (atom true)
          page-b (fn [_]
                   (let [v @src]
                     (when (compare-and-set! write? true false)
                       @(future (reset! src "next")))
                     [:div "v=" v]))
          {:keys [app* tab-id fulls rerender! cleanup!]}
          (setup-tab [["/a" {:name :a :get (fn [_] [:div "a"])}]
                      ["/b" {:name :b :get page-b :watches [src]}]])]
      (try
        (state/set-tab-route! app* tab-id {:name :b :path "/b" :path-params {} :query-params {}})
        (render/register-render-fn! app* tab-id page-b)
        (reset! fulls 0)
        (rerender!)
        (is (= 1 @fulls) "the write re-renders the page")
        (finally (cleanup!))))))

(deftest partial-render-records-the-dep-values-its-body-read
  (testing "a dep written while a partial render runs: :dep-vals is what the body read"
    (let [write? (atom false)
          {:keys [app* tab-id cleanup!]}
          (setup-tab
            (fn [_]
              (let [a* (h/tab-cursor :a 0)]
                [:div
                 (h/reactive {:key :r} [a*]
                             (let [a @a*]
                               (when (compare-and-set! write? true false)
                                 @(future (reset! a* 2)))
                               [:span (str a)]))])))]
      (try
        (swap! app* assoc-in [:tabs tab-id :data :a] 1)
        (reset! write? true)
        (subview/partial-render app* tab-id "r_T_r")
        (is (= [1] (:dep-vals (subview/get-subview app* tab-id "r_T_r"))))
        (finally (cleanup!))))))
