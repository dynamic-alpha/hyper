(ns ^:no-doc hyper.expr
  "Clojure → Datastar expression transpiler.

   Write Datastar (data-*) expressions as s-expressions with hyper's own
   vocabulary — signals are atoms here exactly as they are in actions:

     (let [open?* (h/local-signal :open false)]
       [:button {:data-on:click (->expr (swap! open?* not))}]   ;; \"($_open = hyper_sc.not($_open))\"
       [:div {:data-show (->expr @open?*)}])                     ;; \"$_open\"

   The same `(reset! sig v)` form means a server round-trip inside
   `h/action` and an instant client-side assignment inside `->expr` —
   the surrounding macro decides where the code runs, not the syntax.

   **Boundary inference** — what is Clojure and what is client-side:

   - Locals (anything bound in the surrounding scope) and non-function
     Clojure `def` vars (unqualified or qualified constants, CSS class
     strings, maps, vectors, static signals) splice at runtime: signal
     objects become `$signal` references, plain values become JS literals.
     No unquoting needed.  A browser binding inside the expression shadows
     an unqualified local or var of the same name.
   - `(reset! sig v)` / `(swap! sig f & args)` on a signal local compile
     to assignments: `$sig = ...`.
   - `@sig` (deref of a local) becomes a `$sig` reference.
   - Keyword-call forms `(:id person)` evaluate as Clojure at runtime and
     splice as literals (keywords are not callable client-side).
   - `~form` explicitly splices any other Clojure expression.
   - `(h/action ...)` (any var tagged `:hyper/datastar-expr`) runs as Clojure
     at render time — registering the action — and contributes its raw
     `@hyperAction(...)` expression, so actions compose inside client-side control
     flow: `(->expr (when (= $key \"Enter\") (h/action ...)))`.
   - Client-param symbols (`$value`, `$checked`, `$key`, `$detail`,
     `$form-data`, and any registered via `hyper.client-params`) expand to
     their client-side JS accessor, the same vocabulary `action` uses:
     `$key` → `evt.key`, `$value` → `evt.target.value`.  These names take
     precedence, so a signal literally named `value` is reached via its
     signal object (`@value*`), not the raw `$value` symbol.
   - Everything else is client-side: `$signal` symbols, `evt`/`el`,
     Datastar actions (`(@post \"/x\")`), JS interop and operators.

   Compilation happens at macro-expansion time via Squint — runtime cost
   is string interpolation of spliced values only.  Output calls squint
   core through the `hyper_sc` global, which hyper serves.

   The transpiler core is ported, with gratitude, from Casey Link's
   datastar-expressions (https://github.com/outskirtslabs/datastar-expressions,
   MIT).  Hyper's additions: macro-time compilation with runtime splicing,
   boundary inference via &env, and atom-vocabulary signal support.

   Covered: the simple, obvious expressions a human would write.  It is
   possible to write forms that produce broken JavaScript — raw strings
   remain the escape hatch everywhere expressions are accepted."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [hyper.actions :as actions]
            [hyper.client-params :as client-params]
            [hyper.datastar :as datastar]
            [hyper.signal :as signal]
            [riddley.compiler :as rc]
            [riddley.walk :as rw]
            [squint.compiler :as squint]))

;; ---------------------------------------------------------------------------
;; Squint special-form overrides
;; ---------------------------------------------------------------------------
;; Compiler macros (squint's :macros option) that replace the defaults.

(defn- expr-raw
  ([_ _] (list 'js* ""))
  ([_ _ x]
   (let [js (str/join (repeat (count x) "~{}"))]
     (concat (list 'js* js) x))))

(def ^:private ^:dynamic *action-locals*
  "An atom of placeholder name to {:body action-body}, bound while compiling.
   Expanding the marker of the action adds :locals, the browser locals it
   uses."
  nil)

(defn- free-symbols
  "Returns the simple symbols that occur free in forms after macroexpansion,
   sorted by name.
   A symbol bound inside forms is not free."
  [forms]
  (let [found (volatile! #{})]
    (with-bindings {clojure.lang.Compiler/LOCAL_ENV {}}
      (rw/walk-exprs simple-symbol?
                     (fn [sym]
                       (when-not (contains? (rc/locals) sym)
                         (vswap! found conj sym))
                       sym)
                     (cons 'do forms)))
    (vec (sort-by str @found))))

(def ^:private ^:dynamic *render-placeholders*
  "The set of placeholder symbols of render locals, bound while compiling."
  #{})

(defn- browser-local?
  "Returns true if sym is bound in locals by the expression itself, not as a
   render local."
  [locals sym]
  (when-let [ident (get locals sym)]
    (not (contains? *render-placeholders* ident))))

(defn- action-locals
  "Expands the marker for a nested action.
   ph is the action's placeholder, syms the symbols in its body and opt-syms
   the symbols in its options.
   Returns (ph {:sym sym}) for the syms that are browser locals and occur free
   in the action, or ph if there are none.
   The action is macroexpanded only if one of syms is a browser local.
   Throws if one of opt-syms is a browser local."
  [_ env ph syms opt-syms]
  (let [locals     (:locals env)
        _          (when-let [sym (first (filter #(browser-local? locals %) opt-syms))]
                     (throw (ex-info (str "Browser local " sym " cannot be used in action options.")
                                     {:local sym})))
        candidates (filterv #(browser-local? locals %) (distinct syms))
        body       (when *action-locals*
                     (get-in @*action-locals* [(name ph) :body]))
        used       (if (and (seq candidates) body)
                     (filterv (set candidates) (free-symbols body))
                     candidates)]
    (when *action-locals*
      (swap! *action-locals* assoc-in [(name ph) :locals] used))
    (if (seq used)
      (list ph (into {} (map (fn [sym] [(keyword sym) sym])) used))
      ph)))

(defn- splice-marker
  "Expands the marker for a form that uses render values.
   Returns client-form if one of syms is a browser local, or server-form
   otherwise."
  [_ env server-form syms client-form]
  (if (some #(browser-local? (:locals env) %) syms)
    client-form
    server-form))

(defn- call-marker
  "Expands the marker for a call with a render local or Clojure var as head.
   Returns the call if f is a browser local.
   Throws otherwise.
   The message names clojure.core/f if that var exists, or js/f otherwise."
  [_ env kind f & args]
  (if (browser-local? (:locals env) f)
    (cons f args)
    (let [client-f (if (resolve (symbol "clojure.core" (name f)))
                     (symbol "clojure.core" (name f))
                     (symbol "js" (name f)))
          var?     (= kind :var)]
      (throw (ex-info (str (if var? "Var " "Render local ")
                           f " cannot be called in an expression. "
                           (if var? "Rename it, or call " "Rename the local, or call ")
                           client-f ".")
                      {(if var? :var :local) f})))))

(def ^:private compiler-macros
  {'expr {'raw           expr-raw
          'action-locals action-locals
          'splice        splice-marker
          'call          call-marker}})

;; ---------------------------------------------------------------------------
;; Pre-processing (form level)
;; ---------------------------------------------------------------------------

(defn- process-client-params
  "Replace client-param symbols ($value, $key, $form-data, … and any
   user-registered ones) with their client-side JS, so expr shares the
   event-accessor vocabulary of `action`: `(= $key \"Enter\")` compiles the
   same as `(= evt.key \"Enter\")`.

   These are the same registry symbols `action` uses; there, they also ride a
   server round-trip, but expr is purely client-side, so only the `:js` is
   emitted.  Because these names take precedence, a Datastar signal literally
   named e.g. `value` must be referenced via its signal object (`@value*`)
   rather than the raw `$value` symbol."
  [form]
  (let [params (client-params/defined-client-params)]
    (walk/postwalk
      (fn [node]
        (if (and (symbol? node) (contains? params node))
          (list 'js* (:js (client-params/definition node)))
          node))
      form)))

(defn- pre-process [form]
  (process-client-params form))

;; ---------------------------------------------------------------------------
;; Post-processing (compiled JS level)
;; ---------------------------------------------------------------------------

(defn- replace-deref
  "(@get \"/x\") reads as ((deref get) \"/x\") and compiles to
   squint_core.deref(get)(...) — restore Datastar's @action syntax."
  [js]
  (-> js
      (str/replace #"hyper_sc\.deref\(hyper_sc\.(get)\)\s*\(" "@$1(")
      (str/replace #"hyper_sc\.deref\(([a-zA-Z_$][a-zA-Z0-9_$]*)\)\s*\(" "@$1(")))

(defn- collect-kebab-signals
  "All $signal symbols containing dashes, as name strings."
  [form]
  (into #{}
        (comp (filter symbol?)
              (map name)
              (filter #(and (str/starts-with? % "$")
                            (str/includes? % "-"))))
        (tree-seq coll? seq form)))

(defn- restore-signal-casing
  "Squint munges $record-id to $record_id; Datastar accepts kebab signal
   names, so restore the original spelling."
  [js form]
  (reduce (fn [s kebab]
            (str/replace s (str/replace kebab "-" "_") kebab))
          js
          (collect-kebab-signals form)))

;; ---------------------------------------------------------------------------
;; Boundary inference
;; ---------------------------------------------------------------------------
;; Walk the expression deciding what is Clojure (spliced at runtime) and
;; what is client-side (compiled by Squint).  Placeholder symbols stand in
;; for spliced values and are substituted into the compiled template at
;; runtime.

(def ^:private deref-sym 'clojure.core/deref)

(defn- deref-form? [form]
  (and (seq? form) (= deref-sym (first form))))

(defn- signal-var?
  "True when `sym` resolves (in the caller's ns at macro-expansion) to a Var
   whose value is a signal object — e.g. a static signal held in a top-level
   def like `hyper.signal/connected?*`.  This lets `->expr` splice deref of
   such vars (`@connected?*`) the same way it splices deref of signal locals,
   so they compile to a `$ref` rather than a broken `squint_core.deref(...)`."
  [sym]
  (and (symbol? sym)
       (when-let [v (try (resolve sym) (catch Exception _ nil))]
         (and (var? v) (signal/any-signal? (deref v))))))

(defn- datastar-expr-head?
  "True when `sym` resolves (in the caller's ns at macro-expansion) to a Var
   marked `:hyper/datastar-expr` — a macro/fn that produces a finished
   Datastar expression, e.g. `h/action`.  Such a form is opaque to Squint:
   `->expr` splices it whole so it runs as Clojure (in render context,
   registering the action) and contributes its raw JS."
  [sym]
  (and (symbol? sym)
       (when-let [v (try (resolve sym) (catch Exception _ nil))]
         (boolean (:hyper/datastar-expr (meta v))))))

(defn- form-symbols
  "Returns the distinct simple symbols in form."
  [form]
  (vec (distinct (filter simple-symbol? (tree-seq coll? seq form)))))

(defn- browser-locals-head?
  "Returns true if sym resolves to a Var marked :hyper/browser-locals, a
   macro that accepts the :hyper.core/locals option."
  [sym]
  (and (symbol? sym)
       (when-let [v (try (resolve sym) (catch Exception _ nil))]
         (boolean (:hyper/browser-locals (meta v))))))

(def ^:private browser-globals
  "Implicit Datastar expression variables that always stay client-side even
   if the caller's namespace defines a var of the same name."
  #{'evt 'el})

(defn- value-var?
  "True when `sym` resolves (in the caller's ns at macro-expansion) to a
   non-core, non-macro, bound Clojure Var whose value is not a function,
   multimethod, or non-signal reference — e.g. a top-level `def` constant
   (CSS class string, number, boolean, nil, keyword, map, vector, set) or a
   static signal / RawExpr."
  [sym]
  (and (symbol? sym)
       (not (contains? browser-globals sym))
       (not= "js" (namespace sym))
       (not (str/starts-with? (name sym) "$"))
       (not (special-symbol? sym))
       (when-let [v (try (resolve sym) (catch Exception _ nil))]
         (and (var? v)
              (not= 'clojure.core (ns-name (.ns ^clojure.lang.Var v)))
              (not (:macro (meta v)))
              (not (:hyper/datastar-expr (meta v)))
              (bound? v)
              (let [val (deref v)]
                (and (not (fn? val))
                     (not (instance? clojure.lang.MultiFn val))
                     (or (datastar/datastar-expr? val)
                         (not (instance? clojure.lang.IDeref val)))))))))

(defn- expr-value-vars
  "Return the distinct unqualified symbols appearing in `forms` that are not
   in `env-locals` and resolve to spliceable Clojure value vars."
  [forms env-locals]
  (into []
        (comp (filter simple-symbol?)
              (remove env-locals)
              (distinct)
              (filter value-var?))
        (tree-seq coll? seq forms)))

(defn- add-placeholder!
  "Register expr for runtime splicing; returns the placeholder symbol.
   mode is :value (signals -> $ref, other values -> JS literal) or
   :signal (must be a signal; -> $ref)."
  [pairs* expr mode]
  (let [ph (symbol (str "__hyper_s" (count @pairs*) "__"))]
    (swap! pairs* conj [(name ph) expr mode])
    ph))

(defn- infer-boundary
  "Transform form, replacing Clojure-side expressions with placeholders.
   env-locals is the set of locally-bound symbols from &env.
   var-syms is the set of unqualified value-var symbols resolved from the
   caller's namespace."
  [form env-locals var-syms pairs*]
  (letfn [(clj? [sym] (and (symbol? sym) (contains? env-locals sym)))
          (vvar? [sym] (and (symbol? sym) (contains? var-syms sym)))
          (xf [node]
            (cond
              ;; 'form — leave quoted forms untouched
              (and (seq? node) (= 'quote (first node)))
              node

              ;; ~form — explicit splice
              (and (seq? node) (= 'clojure.core/unquote (first node)))
              (add-placeholder! pairs* (second node) :value)

              ;; (reset! sig v) -> (set! $sig v), unless a browser local
              ;; shadows sig
              (and (seq? node) (= 'reset! (first node)))
              (let [[_ target v] node
                    ph           (add-placeholder! pairs* target :signal)
                    v            (xf v)]
                (list 'expr/splice
                      (list 'set! ph v)
                      (if (symbol? target) [target] [])
                      (list 'reset! target v)))

              ;; (swap! sig f & args) -> (set! $sig (f $sig & args)), unless
              ;; a browser local shadows sig
              (and (seq? node) (= 'swap! (first node)))
              (let [[_ target f & args] node
                    ph                  (add-placeholder! pairs* target :signal)
                    args                (map xf args)]
                (list 'expr/splice
                      (list 'set! ph (xf (list* f ph args)))
                      (if (symbol? target) [target] [])
                      (list* 'swap! target f args)))

              ;; @local or @signal-var -> $ref / literal splice, unless a
              ;; browser local shadows the name
              (and (deref-form? node)
                   (or (clj? (second node))
                       (signal-var? (second node))))
              (list 'expr/splice
                    (add-placeholder! pairs* (second node) :value)
                    [(second node)]
                    node)

              ;; (:kw m): keyword calls are Clojure, not client-side, unless
              ;; a browser local shadows a name in them
              (and (seq? node) (keyword? (first node)))
              (list 'expr/splice
                    (add-placeholder! pairs* node :value)
                    (form-symbols (rest node))
                    (cons (first node) (map xf (rest node))))

              ;; (action ...) and friends — a form producing a finished
              ;; Datastar expression.  Splice the whole form as Clojure; it
              ;; contributes its raw JS at runtime.
              (and (seq? node) (datastar-expr-head? (first node))
                   (not (browser-locals-head? (first node))))
              (add-placeholder! pairs* node :value)

              ;; A form marked :hyper/browser-locals also gets a marker that
              ;; lets Squint report which browser locals its body uses.
              (and (seq? node) (datastar-expr-head? (first node)))
              (let [ph          (add-placeholder! pairs* node :action)
                    [opts body] (if (actions/options? (second node))
                                  [(second node) (nnext node)]
                                  [nil (rest node)])]
                (when *action-locals*
                  (swap! *action-locals* assoc (name ph) {:body body}))
                (list 'expr/action-locals ph (form-symbols body) (form-symbols opts)))

              ;; calls: keep the head symbol (or @action head) client-side,
              ;; transform arguments
              (and (seq? node) (clj? (first node)))
              (list* 'expr/call :local (first node) (map xf (rest node)))

              (and (seq? node) (vvar? (first node)))
              (list* 'expr/call :var (first node) (map xf (rest node)))

              (and (seq? node) (qualified-symbol? (first node)) (value-var? (first node)))
              (throw (ex-info (str "Var " (first node) " cannot be called in an expression.")
                              {:var (first node)}))

              (seq? node)
              (let [[head & args] node]
                (if (or (symbol? head) (deref-form? head))
                  (cons head (map xf args))
                  (cons (xf head) (map xf args))))

              (vector? node) (mapv xf node)
              (map? node)    (into {} (map (fn [[k v]] [(xf k) (xf v)])) node)
              (set? node)    (into #{} (map xf) node)

              ;; Qualified Clojure value var (Squint :locals only matches
              ;; simple symbols, and qualified symbols cannot be shadowed by
              ;; browser locals)
              (and (qualified-symbol? node) (value-var? node))
              (add-placeholder! pairs* node :value)

              :else node))]
    (xf form)))

;; ---------------------------------------------------------------------------
;; Compilation
;; ---------------------------------------------------------------------------

(defonce ^{:doc "Munged squint core names referenced by compiled expressions."}
  core-vars*
  (atom (sorted-set)))

(defn use-core-vars!
  "Adds names to core-vars*.
   names is a set of munged squint core names.
   Returns js."
  [names js]
  (when-not (every? @core-vars* names)
    (swap! core-vars* into names))
  js)

(defn- compile-form*
  "Returns {:js ... :used-core-vars ...} for a single (boundary-inferred) form.
   locals is a map of render local to its placeholder symbol."
  [form locals]
  (let [processed (pre-process form)
        ;; pr-str, not str, because embedded lazy seqs from the boundary walk would
        ;; stringify as "clojure.lang.LazySeq@hash" under str.
        {:keys [body used-core-vars]}
        (squint/compile* (pr-str processed)
                         {:elide-imports true
                          :elide-exports true
                          :top-level     false
                          :context       :expr
                          :core-alias    "hyper_sc"
                          :macros        compiler-macros
                          :locals        locals})]
    {:js             (-> body
                         replace-deref
                         (restore-signal-casing processed)
                         (str/replace #"\n" " ")
                         str/trim
                         (str/replace #";$" ""))
     :used-core-vars used-core-vars}))

(defn compile-form
  "Compile a single (boundary-inferred) form to a Datastar expression
   string.  Public for testing."
  [form]
  (:js (compile-form* form {})))

;; ---------------------------------------------------------------------------
;; Runtime splicing
;; ---------------------------------------------------------------------------

(defn splice
  "Encode a spliced runtime value.  :signal mode requires a signal object
   (the target of reset!/swap!); :value mode renders anything implementing
   DatastarExpr (signals -> $ref, actions -> raw @post(...)) as raw JS and
   everything else as a JS literal."
  [v mode]
  (case mode
    :signal (if (signal/any-signal? v)
              (signal/js-ref v)
              (throw (ex-info "reset!/swap! target in an expression must be a signal"
                              {:value v})))
    :value  (if (datastar/datastar-expr? v)
              (datastar/-datastar-js v)
              (signal/clj->js-literal v))))

(defn substitute
  "Replace placeholders in a compiled template with spliced runtime values.
   Returns a `RawExpr` carrying any `:on-render` callbacks from spliced
   `RawExpr` values."
  [template pairs]
  (let [js        (reduce (fn [s [ph v mode]] (str/replace s ph (splice v mode)))
                          template
                          pairs)
        callbacks (into []
                        (keep (fn [[_ v mode]]
                                (when (and (= :value mode) (instance? hyper.datastar.RawExpr v))
                                  (:on-render v))))
                        pairs)]
    (datastar/raw-expr js (when (seq callbacks)
                            (fn [] (run! #(%) callbacks))))))

;; ---------------------------------------------------------------------------
;; The macro
;; ---------------------------------------------------------------------------

(defn- action-with-locals
  "Returns the action form with the browser locals it uses added to its
   options, or form if locals is empty."
  [[head & args :as form] locals]
  (if (empty? locals)
    form
    (let [[opts & more] args]
      (if (actions/options? opts)
        (list* head (assoc opts :hyper.core/locals locals) more)
        (list* head {:hyper.core/locals locals} args)))))

(defmacro ->expr
  "Compile Clojure forms into a Datastar expression, a `hyper.datastar/RawExpr`.

   Signals use atom vocabulary — reset!, swap!, deref — exactly as in
   actions, but compile to instant client-side signal operations.  Locals
   splice automatically; `evt`, `el`, `$signal` symbols, Datastar actions
   ((@post \"/x\")) and JS interop pass through to the client.  Multiple
   forms compile as one `do`.

   Examples:
     (->expr (swap! open?* not))                ;; \"($_open = hyper_sc.not($_open))\"
     (->expr (reset! query* evt.target.value))
     (->expr (when (= evt.key \"Enter\") (@post \"/search\")))
     (->expr (set! $count 0))                   ;; raw Datastar style works too
     (->expr (reset! person-id* (:id person)))  ;; keyword calls are Clojure

   Compilation happens at macro-expansion; spliced values interpolate at
   runtime.  See the hyper.expr namespace docs for boundary rules."
  [& forms]
  (let [env-locals (set (keys &env))
        var-syms   (expr-value-vars forms env-locals)
        var-set    (set var-syms)
        pairs*     (atom [])
        locals*    (atom {})
        render     (into {}
                         (map (fn [sym] [sym (add-placeholder! pairs* sym :value)]))
                         (concat env-locals var-syms))
        compiled   (binding [*action-locals*       locals*
                             *render-placeholders* (set (vals render))]
                     (compile-form* (infer-boundary (cons 'do forms) env-locals var-set pairs*) render))
        template   (:js compiled)
        names      (:used-core-vars compiled)
        pairs      (into []
                         (comp (filter (fn [[ph]] (str/includes? template ph)))
                               (map (fn [[ph form mode]]
                                      (if (= :action mode)
                                        [ph (action-with-locals form (get-in @locals* [ph :locals])) :value]
                                        [ph form mode]))))
                         @pairs*)
        js         (if (empty? pairs)
                     template
                     `(substitute ~template
                                  [~@(map (fn [[ph expr mode]] [ph expr mode]) pairs)]))]
    `(datastar/raw-expr
       ~(if (seq names)
          `(use-core-vars! ~(set names) ~js)
          js))))
