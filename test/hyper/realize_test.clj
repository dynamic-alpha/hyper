(ns hyper.realize-test
  (:require [clojure.test :refer [deftest is testing]]
            [dev.onionpancakes.chassis.core :as c]
            [hyper.datastar :as datastar]
            [hyper.subview :as subview]))

;; A Node type that is not built in, expanded by Chassis while writing.
(deftype Repeat [n node]
  c/Node
  (branch? [_] true)
  (children [_] (repeat n node)))

;; An IDeref with its own attribute fragment, like hyper's signals.
(deftype Named [nm]
  clojure.lang.IDeref
  (deref [_] (throw (ex-info "Named must not be dereffed" {})))
  c/AttributeValueFragment
  (attribute-value-fragment [_] nm))

(defmethod c/resolve-alias ::card
  [_ attrs content]
  [:section.card attrs (seq content)])

(defn- counting
  "A map of counters and a tree whose deferred nodes bump them."
  []
  (let [n    (atom {})
        hit! (fn [k v] (swap! n update k (fnil inc 0)) v)]
    {:n    n
     :tree [:div {:title  (delay (hit! :attr-delay "t<"))
                  :alt    (fn [] (hit! :attr-fn "a&"))
                  :class  (map (fn [x] (fn [] (hit! :class-fn (str "c" x)))) [1 2])
                  :style  {:width (fn [] (hit! :style-fn "1px")) :color "red"}
                  :hidden false
                  :lang   nil
                  :data-x (Named. "sig")}
            (for [i (range 2)]
              [:ul (for [j (range 2)] [:li i j "<&>"])])
            (fn [] (hit! :fn [:span "fn"]))
            (delay (hit! :delay [:b "delay"]))
            (eduction (map #(hit! :eduction [:i %])) (range 2))
            [::card {:id "c"} (map (fn [x] [:p x]) [1 2])]
            (Repeat. 2 [:hr])
            (c/raw "<!-- raw -->")
            nil
            42]}))

(deftest realize-writes-the-same-html
  (let [{:keys [tree]} (counting)]
    (is (= (c/html tree) (c/html (subview/realize tree))))))

(deftest realize-evaluates-each-deferred-node-once
  (let [{:keys [n tree]} (counting)
        realized         (subview/realize tree)]
    (is (= {:attr-delay 1 :attr-fn 1 :class-fn 2 :style-fn 1 :fn 1 :delay 1 :eduction 2} @n))
    (testing "writing the realized tree evaluates nothing"
      (c/html realized)
      (c/html realized)
      (is (= {:attr-delay 1 :attr-fn 1 :class-fn 2 :style-fn 1 :fn 1 :delay 1 :eduction 2} @n)))))

(deftest realize-evaluates-in-chassis-order
  (let [order (atom [])
        at!   (fn [k] (fn [] (swap! order conj k) (name k)))
        tree  [:div {:title (at! :div-attr)}
               (at! :first)
               [:p {:title (at! :p-attr)} (at! :p-child)]
               (map (fn [k] (at! k)) [:lazy-1 :lazy-2])
               (at! :last)]]
    (subview/realize tree)
    (let [realized @order]
      (reset! order [])
      (c/html tree)
      (is (= @order realized)))))

(deftest realize-keeps-unchanged-subtrees
  (let [static [:div {:class "a"} [:p "x"] [:ul [:li 1]]]]
    (is (identical? static (subview/realize static))))
  (let [static [:p "x"]
        tree   [:div static (fn [] [:span])]]
    (is (identical? static (second (subview/realize tree))))))

(deftest realize-skips-marked-subtrees
  (let [calls  (atom 0)
        marked (subview/mark-realized [:div (fn [] (swap! calls inc) "x")])]
    (is (identical? marked (second (subview/realize [:main marked (fn [] "y")]))))
    (is (zero? @calls))))

(deftest realize-walks-vectors-built-from-marked-ones
  (let [calls    (atom 0)
        extended (conj (subview/mark-realized [:div [:p "kept"]])
                       (fn [] (swap! calls inc) [:span "added"]))
        realized (subview/realize [:main extended])]
    (is (= 1 @calls))
    (c/html realized)
    (is (= 1 @calls) "writing evaluates nothing more")
    (is (= "<main><div><p>kept</p><span>added</span></div></main>" (c/html realized)))))

;; Extended to AttributeValueFragment only after it was first realized.
(deftype Late [nm]
  clojure.lang.IDeref
  (deref [_] (str "deref-" nm)))

(deftest realize-follows-protocol-extensions-made-later
  (is (= "<i title=\"deref-a\"></i>" (c/html (subview/realize [:i {:title (Late. "a")}]))))
  (extend-protocol c/AttributeValueFragment
    Late
    (attribute-value-fragment [this] (str "own-" (.-nm ^Late this))))
  (let [realized (subview/realize [:i {:title (Late. "b")}])]
    (is (instance? Late (get-in realized [1 :title])) "left for its own implementation")
    (is (= "<i title=\"own-b\"></i>" (c/html realized)))))

(deftest realize-leaves-values-that-write-themselves
  (testing "an IDeref with its own attribute fragment is not dereffed"
    (is (= "<input data-bind=\"sig\">" (c/html (subview/realize [:input {:data-bind (Named. "sig")}])))))
  (testing "a RawExpr's on-render runs when written, not when realized"
    (let [renders (atom 0)
          expr    (datastar/raw-expr "go()" #(swap! renders inc))
          tree    (subview/realize [:button {:data-on:click expr} "Go"])]
      (is (zero? @renders))
      (c/html tree)
      (is (= 1 @renders)))))

(deftest realize-keeps-chassis-errors-for-non-string-attribute-values
  (doseq [v [1 nil ["a" "b"]]]
    (let [tree [:div {:title (delay v)}]
          err  #(try (c/html %) nil (catch Exception e (class e)))]
      (is (some? (err tree)))
      (is (= (err tree) (err (subview/realize tree)))))))

(deftest realize-limits-depth
  (let [deep (reduce (fn [node _] [:div node]) [:span] (range 2000))]
    (is (thrown-with-msg? IllegalArgumentException #"Stack max depth exceeded"
                          (subview/realize deep)))))
