(ns hyper.expr-test
  "Unit tests for hyper.expr — the Clojure → Datastar expression transpiler."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [dev.onionpancakes.chassis.core :as c]
            [hyper.context :as context]
            [hyper.core :as h]
            [hyper.datastar :as datastar]
            [hyper.expr :as expr :refer [->expr]]
            [hyper.signal :as signal]
            [hyper.state :as state]))

(defn- local-sig [nm default]
  (signal/->LocalSignal (str "_" nm) (str "_" nm) default))

(defn- sig [js-name]
  (signal/->Signal js-name js-name [(keyword js-name)] (atom {}) "t1" nil))

(defmacro ^:private rendering
  "Evaluate body inside a minimal render context so `h/action` can register
   and produce its expression."
  [app-state* & body]
  `(binding [context/*request*          {:hyper/session-id "s"         :hyper/tab-id "t"
                                         :hyper/app-state  ~app-state* :hyper/router nil}
             context/*action-idx*       (atom 0)
             context/*rendered-actions* (atom {})]
     ~@body))

(defn- new-tab []
  (let [app-state* (atom (state/init-state))]
    (state/get-or-create-tab! app-state* "s" "t")
    app-state*))

;; ---------------------------------------------------------------------------
;; Raw Datastar style (no locals)
;; ---------------------------------------------------------------------------

(deftest test-raw-datastar-style
  (testing "set! on $signals"
    (is (= "($count = 0)" (str (->expr (set! $count 0))))))

  (testing "kebab-case signal names are preserved"
    (is (= "($record-id = 5)" (str (->expr (set! $record-id 5))))))

  (testing "namespaced signals"
    (is (= "($person.name = \"alice\")" (str (->expr (set! $person.name "alice"))))))

  (testing "actions"
    (is (= "@post(\"/update\")" (str (->expr (@post "/update")))))
    (is (= "@get(\"/poke\")" (str (->expr (@get "/poke"))))))

  (testing "multiple forms compile as one do"
    (is (= "(() => { $a = 1; return @get(\"/x\") })()" (str (->expr (set! $a 1) (@get "/x"))))))

  (testing "an attribute renders the expression after return"
    (is (= "<div data-text=\"return ($a)\"></div>"
           (c/html [:div {:data-text (->expr $a)}]))))

  (testing "evt and el pass through as client-side symbols"
    (is (= "(evt.key === \"Enter\")" (str (->expr (= evt.key "Enter")))))
    (is (str/includes? (str (->expr (.focus el))) "el.focus()"))))

;; ---------------------------------------------------------------------------
;; Core references use the hyper_sc alias
;; ---------------------------------------------------------------------------

(deftest test-sandbox-safe-output
  (testing "= with a literal compiles to ==="
    (let [out (str (->expr (and (= $a 1) (or $b evt.shiftKey))))]
      (is (str/includes? out "($a === 1)"))
      (is (str/includes? out "&&"))
      (is (str/includes? out "evt.shiftKey"))))

  (testing "not= compiles to hyper_sc._EQ_"
    (is (= "!hyper_sc._EQ_($name, \"\")" (str (->expr (not= $name ""))))))

  (testing "str compiles to a template literal"
    (is (= "`${\"n=\"}${$n??''}`" (str (->expr (str "n=" $n))))))

  (testing "when compiles to a ternary"
    (let [out (str (->expr (when $open (@post "/x"))))]
      (is (str/includes? out "?"))
      (is (str/includes? out "@post"))))

  (testing "no squint_core references in any output"
    (doseq [out [(str (->expr (and $a $b $c)))
                 (str (->expr (or $a $b)))
                 (str (->expr (not $a)))
                 (str (->expr (= $a $b $c)))
                 (str (->expr (not= $a $b)))
                 (str (->expr (str $a "x" $b)))
                 (str (->expr (when $a (set! $b 1) (set! $c 2))))
                 (str (->expr (if $a 1 2)))
                 (str (->expr (println "dbg" $a)))
                 (str (->expr (+ $a 1)))
                 (str (->expr (< $a 5)))]]
      (is (not (str/includes? out "squint_core")) out))))

;; ---------------------------------------------------------------------------
;; Boundary inference — signals as atoms
;; ---------------------------------------------------------------------------

(deftest test-signal-atom-vocabulary
  (testing "swap! with not — the toggle idiom"
    (let [open?* (local-sig "open" false)]
      (is (= "($_open = hyper_sc.not($_open))" (str (->expr (swap! open?* not)))))))

  (testing "swap! with inc and with extra args"
    (let [n* (local-sig "n" 0)]
      (is (= "($_n = ($_n + 1))" (str (->expr (swap! n* inc)))))
      (is (= "($_n = ($_n + 5))" (str (->expr (swap! n* + 5)))))))

  (testing "reset! and swap! on a browser local shadowing a signal compile to client code"
    #_{:clj-kondo/ignore [:unused-binding]}
    (let [n* (local-sig "n" 0)]
      (is (= "(() => { const n_STAR__1 = hyper_sc.atom(0); return hyper_sc.reset_BANG_(n_STAR__1, 1);  })()"
             (str (->expr (let [n* (atom 0)] (reset! n* 1))))))
      (is (= "(() => { const n_STAR__1 = hyper_sc.atom(0); return hyper_sc.swap_BANG_(n_STAR__1, hyper_sc._PLUS_, 2);  })()"
             (str (->expr (let [n* (atom 0)] (swap! n* + 2))))))))

  (testing "reset! from a client-side value"
    (let [query* (sig "searchQuery")]
      (is (= "($searchQuery = evt.target.value)"
             (str (->expr (reset! query* evt.target.value)))))))

  (testing "deref reads as a signal reference"
    (let [name* (sig "userName")]
      (is (= "!hyper_sc._EQ_($userName, \"\")" (str (->expr (not= @name* "")))))
      (is (= "$userName" (str (->expr @name*))))))

  (testing "the full guard + assign + action composition"
    (let [query* (sig "q")]
      (is (= (str "(((evt.key === \"Enter\")) ? "
                  "((() => { $q = evt.target.value; return @post(\"/search\") })()) : (null))")
             (str (->expr (when (= evt.key "Enter")
                            (reset! query* evt.target.value)
                            (@post "/search"))))))))

  (testing "reset!/swap! on a non-signal throws at runtime"
    (let [x 5]
      (is (thrown-with-msg? Exception #"must be a signal"
                            (str (->expr (reset! x 1))))))))

;; ---------------------------------------------------------------------------
;; Boundary inference — locals and Clojure data
;; ---------------------------------------------------------------------------

(deftest test-value-splicing
  (testing "locals splice as JS literals"
    (let [factor 2
          label  "a'b"]
      (is (= "($scaled = ($raw * 2))" (str (->expr (set! $scaled (* $raw factor))))))
      (is (= "($label = 'a\\'b')" (str (->expr (set! $label label))))
          "strings are escaped JS literals")))

  (testing "keyword-call forms evaluate as Clojure"
    (let [person {:id 1234 :name "alice"}]
      (is (= "($person-id = 1234)" (str (->expr (set! $person-id (:id person))))))
      (is (= "($person-name = 'alice')" (str (->expr (set! $person-name (:name person))))))))

  (testing "explicit unquote still works as the escape hatch"
    (let [v 42]
      (is (= "($x = 43)" (str (->expr (set! $x ~(inc v))))))))

  (testing "collections splice as JS literals"
    (let [xs [1 2 3]]
      (is (= "($items = [1, 2, 3])" (str (->expr (set! $items xs))))))))

;; ---------------------------------------------------------------------------
;; Compile-once semantics
;; ---------------------------------------------------------------------------

(deftest test-macro-time-compilation
  (testing "no splices: expansion wraps a constant string"
    (is (= '(hyper.datastar/raw-expr "($count = 0)")
           (macroexpand-1 '(hyper.expr/->expr (set! $count 0))))))

  (testing "with splices: expansion is a substitute call over a compiled template"
    ;; macroexpand-1 has no &env locals, so use the explicit unquote form
    ;; to exercise the splice path.
    (let [expansion (second (macroexpand-1 '(hyper.expr/->expr (set! $x ~(compute)))))]
      (is (seq? expansion))
      (is (= 'hyper.expr/substitute (first expansion)))
      (is (string? (second expansion)) "template compiled at expansion, not per call")))

  (testing "evaluating an expansion records its squint core names in core-vars*"
    (let [expansion (macroexpand-1 '(hyper.expr/->expr (or $a $b)))]
      (with-redefs [expr/core-vars* (atom (sorted-set))]
        (eval expansion)
        (is (contains? @expr/core-vars* "truth_"))))))

;; ---------------------------------------------------------------------------
;; Deref of static signal vars (e.g. the connection signals)
;; ---------------------------------------------------------------------------

(deftest test-deref-signal-var
  (testing "deref of a top-level var holding a signal splices to a $ref"
    (is (= "hyper_sc.not($_hyperConnected)"
           (str (->expr (not @signal/connected?*)))))
    (is (= "($_hyperConnection === \"reconnecting\")"
           (str (->expr (= @signal/connection* :reconnecting))))))

  (testing "keyword and string tokens compile identically"
    (is (= (str (->expr (= @signal/connection* :open)))
           (str (->expr (= @signal/connection* "open"))))))

  (testing "deref of a non-signal var is left to the client (no splice)"
    (is (str/includes? (str (->expr (not @some-undefined-thing)))
                       "hyper_sc.deref"))))

;; ---------------------------------------------------------------------------
;; DatastarExpr splicing — signals and actions ride one dispatch
;; ---------------------------------------------------------------------------

(deftest test-splice-datastar-expr
  (testing "signals splice to their $ref via the protocol"
    (is (= "$userName" (expr/splice (sig "userName") :value)))
    (is (= "$_open" (expr/splice (local-sig "open" false) :value))))

  (testing "a RawExpr splices as raw JS, not a quoted literal"
    (is (= "@post('/x')" (expr/splice (datastar/raw-expr "@post('/x')") :value))))

  (testing "ordinary values fall back to JS literals"
    (is (= "'hi'" (expr/splice "hi" :value)))
    (is (= "[1, 2, 3]" (expr/splice [1 2 3] :value))))

  (testing ":signal mode stays strict — a RawExpr is not an assignment target"
    (is (thrown-with-msg? Exception #"must be a signal"
                          (expr/splice (datastar/raw-expr "@post('/x')") :signal)))))

;; ---------------------------------------------------------------------------
;; Actions embedded inside expr
;; ---------------------------------------------------------------------------

(deftest test-action-in-expr
  (testing "a bare action splices its raw @hyperAction(...) into the expression"
    (let [app-state* (new-tab)]
      (rendering app-state*
                 (is (= "@hyperAction('a_t_1')"
                        (str (h/expr (h/action (reset! (h/tab-cursor :q) 1)))))))))

  (testing "an action guarded by a client-side condition compiles to a ternary"
    (let [app-state* (new-tab)]
      (rendering app-state*
                 (let [out (str (h/expr (when (= evt.key "Enter")
                                          (h/action (reset! (h/tab-cursor :q) 2)))))]
                   (is (str/includes? out "evt.key === \"Enter\""))
                   (is (str/includes? out "@hyperAction('a_t_1')"))
                   (is (str/includes? out "?"))
                   (is (not (str/includes? out "action(")))))))

  (testing "the embedded action is registered in render state at render time"
    (let [app-state* (new-tab)]
      (rendering app-state*
                 (str (h/expr (h/action (reset! (h/tab-cursor :q) 3))))
                 (is (contains? @context/*rendered-actions* "a_t_1"))))))

;; ---------------------------------------------------------------------------
;; Client-param vocabulary in expr ($value, $key, …)
;; ---------------------------------------------------------------------------

(deftest test-client-params-in-expr
  (testing "client-param symbols expand to their client-side JS"
    (is (= "(evt.key === \"Enter\")" (str (->expr (= $key "Enter")))))
    (is (= "evt.target.checked" (str (->expr $checked))))
    (is (= "evt.detail" (str (->expr $detail))))
    (is (= "Object.fromEntries(new FormData(evt.target.closest('form')))"
           (str (->expr $form-data)))))

  (testing "$value assigns a signal the same as evt.target.value"
    (let [q* (sig "q")]
      (is (= (str (->expr (reset! q* evt.target.value)))
             (str (->expr (reset! q* $value)))))))

  (testing "non-param $signals still pass through untouched"
    (is (= "($count = 0)" (str (->expr (set! $count 0)))))
    (let [name* (sig "userName")]
      (is (= "$userName" (str (->expr @name*))))))

  (testing "a client-param guard composes with an embedded action's own params"
    (let [app-state* (new-tab)]
      (rendering app-state*
                 (let [out (str (h/expr (when (= $key "Enter")
                                          (h/action (reset! (h/tab-cursor :q) $value)))))]
                   (is (str/includes? out "evt.key === \"Enter\""))
                   (is (str/includes? out "@hyperAction('a_t_1', {value:evt.target.value})")))))))

(deftest test-client-param-from-expr
  ;; The param is registered only for this test (other tests list the
  ;; defined params), so the forms using it are compiled with eval.
  (let [js (str (->expr {:meta (or (.-metaKey evt) (.-ctrlKey evt))}))]
    (.addMethod ^clojure.lang.MultiFn hyper.client-params/client-param '$test-mods
                (fn [_] {:js js :key "testMods"}))
    (try
      (testing "an action passes it as an expression"
        (let [app-state* (new-tab)]
          (rendering app-state*
                     (is (= (str "@hyperAction('a_t_1', {testMods:" js "})")
                            (:js (eval `(h/action (prn ~'$test-mods)))))))))
      (testing "an expression embeds it as an expression"
        (is (str/includes? (str (eval `(->expr (.-meta ~'$test-mods)))) (str js ".meta"))))
      (finally
        (remove-method hyper.client-params/client-param '$test-mods)))))

(defmacro ^{:hyper/datastar-expr true} fixed-expr [& _]
  `(datastar/raw-expr "@fixed()"))

(deftest test-datastar-expr-without-browser-locals
  (testing "a :hyper/datastar-expr form without :hyper/browser-locals gets no browser locals"
    (is (= "(() => { const q_1 = evt.detail; return @fixed();  })()"
           (str (->expr (let [q evt.detail] (fixed-expr q))))))))

;; ---------------------------------------------------------------------------
;; Namespace def vars
;; ---------------------------------------------------------------------------

(def ^:private hidden-cls "invisible opacity-0")
(def ^:private max-items 25)
(def ^:private default-flag false)
(def ^:private empty-val nil)
(def ^:private cls-map {:active "is-active"})
(def ^:dynamic *dynamic-cls* "initial-cls")
(def ^:private server-atom (atom 1))

(deftest test-def-var-splicing
  (testing "unqualified def vars splice in map-key and value positions like locals"
    (let [open*     (local-sig "open" false)
          local-cls hidden-cls
          strip-gen #(str/replace % #"G__\d+" "G__N")]
      (is (= (strip-gen (str (->expr {local-cls (not @open*)})))
             (strip-gen (str (->expr {hidden-cls (not @open*)})))))
      (is (str/includes? (str (->expr {hidden-cls (not @open*)}))
                         "['invisible opacity-0'] = hyper_sc.not($_open)"))
      (is (= (str (->expr (when @open* local-cls)))
             (str (->expr (when @open* hidden-cls)))))
      (is (= "((hyper_sc.truth_($_open)) ? ('invisible opacity-0') : (null))"
             (str (->expr (when @open* hidden-cls)))))))

  (testing "qualified def vars splice in map-key and value positions"
    (let [open* (local-sig "open" false)]
      (is (str/includes? (str (->expr {hyper.expr-test/hidden-cls (not @open*)}))
                         "['invisible opacity-0'] = hyper_sc.not($_open)"))
      (is (= "((hyper_sc.truth_($_open)) ? ('invisible opacity-0') : (null))"
             (str (->expr (when @open* hyper.expr-test/hidden-cls)))))))

  (testing "various non-function def constant types splice cleanly"
    (is (= "($n = 25)" (str (->expr (set! $n max-items)))))
    (is (= "($flag = false)" (str (->expr (set! $flag default-flag)))))
    (is (= "($v = null)" (str (->expr (set! $v empty-val)))))
    (is (= "($m = {active: 'is-active'})" (str (->expr (set! $m cls-map)))))
    (is (= "($cls = 'is-active')" (str (->expr (set! $cls (:active cls-map)))))))

  (testing "var values are read at runtime (supports dynamic binding and REPL redef)"
    (let [render-expr (fn [] (str (->expr (when $open *dynamic-cls*))))]
      (is (= "((hyper_sc.truth_($open)) ? ('initial-cls') : (null))" (render-expr)))
      (binding [*dynamic-cls* "rebound-cls"]
        (is (= "((hyper_sc.truth_($open)) ? ('rebound-cls') : (null))" (render-expr))))))

  (testing "lexical local shadows def var of the same name"
    #_{:clj-kondo/ignore [:unused-binding]}
    (let [hidden-cls "from-local"]
      (is (= "((hyper_sc.truth_($open)) ? ('from-local') : (null))"
             (str (->expr (when $open hidden-cls)))))))

  (testing "browser let/fn bindings shadow unqualified def vars"
    (is (= "(() => { const hidden_cls_1 = \"browser\"; return hidden_cls_1;  })()"
           (str (->expr (let [hidden-cls "browser"] hidden-cls)))))
    (is (= "(() => { const hidden_cls_1 = 'invisible opacity-0'; return hidden_cls_1;  })()"
           (str (->expr (let [hidden-cls hidden-cls] hidden-cls)))))
    (is (= "(function (hidden_cls) { return hidden_cls;  })(\"x\")"
           (str (->expr ((fn [hidden-cls] hidden_cls) "x"))))))

  (testing "quoted def vars are not spliced"
    (is (= "\"hidden-cls\"" (str (->expr 'hidden-cls))))
    (is (= "\"hyper.expr-test/hidden-cls\"" (str (->expr 'hyper.expr-test/hidden-cls)))))

  (testing "calling a def value var throws at compile time unless shadowed by a browser local"
    (is (= "Var hidden-cls cannot be called in an expression. Rename it, or call js/hidden-cls."
           (binding [*ns* (the-ns 'hyper.expr-test)]
             (try (eval '(hyper.expr/->expr (hidden-cls 1)))
                  nil
                  (catch Exception e (ex-message (ex-cause e)))))))
    (is (= "Var hyper.expr-test/hidden-cls cannot be called in an expression."
           (binding [*ns* (the-ns 'hyper.expr-test)]
             (try (eval '(hyper.expr/->expr (hyper.expr-test/hidden-cls 1)))
                  nil
                  (catch Exception e (ex-message (ex-cause e)))))))
    (is (= "(() => { const hidden_cls_1 = (function (x) { return x;  }); return hidden_cls_1(1);  })()"
           (str (->expr (let [hidden-cls (fn [x] x)] (hidden-cls 1)))))))

  (testing "non-signal IDeref vars (like atoms) are not spliced as broken literals"
    (is (str/includes? (str (->expr @server-atom)) "hyper_sc.deref")))

  (testing "a def var referenced inside a nested h/action is not captured as a browser local"
    (let [app-state* (new-tab)]
      (rendering app-state*
                 (let [out (str (h/expr (let [q evt.target.value]
                                          (h/action (reset! (h/tab-cursor :hit) [q hidden-cls])))))]
                   (is (str/includes? out "{\"q\": q_"))
                   (is (not (str/includes? out "\"hidden-cls\""))))))))
