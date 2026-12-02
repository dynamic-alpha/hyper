(ns ^:no-doc hyper.datastar
  "The Datastar-expression boundary type.

   `RawExpr` wraps a finished Datastar/JS expression string (e.g. the
   `@hyperAction(...)` an `h/action` produces).  It exists so the same value can be
   used in two contexts without the caller choosing between them:

   - as a hiccup attribute value — it renders as `return (<js>)`,
     escaped for the HTML attribute context (via Chassis);
   - spliced inside `h/expr` — it contributes its raw JS, not a quoted JS
     string literal (via the `DatastarExpr` protocol).

   Signals implement `DatastarExpr` too (yielding their `$ref`), so both ride
   the same splice path; anything that does not implement it falls back to a
   JavaScript literal.

   A `RawExpr` may also carry an optional zero-arg `on-render` callback that
   runs whenever the expression is realized (serialized as an attribute or
   spliced into `h/expr`)."
  (:require [dev.onionpancakes.chassis.core :as c]))

(defprotocol DatastarExpr
  (-datastar-js [x]
    "The raw Datastar/JS expression source for x, embeddable verbatim in a
     compiled expression."))

(defn datastar-expr?
  "True when x renders as a raw Datastar expression (implements DatastarExpr)."
  [x]
  (satisfies? DatastarExpr x))

(defrecord RawExpr [js on-render]
  DatastarExpr
  (-datastar-js [_]
    (when on-render (on-render))
    js)
  Object
  (toString [_] js))

(defn- combine-callbacks
  [f g]
  (cond
    (nil? f) g
    (nil? g) f
    :else    (fn [] (f) (g))))

(defn raw-expr
  "Wrap a finished Datastar expression string as a RawExpr.  Idempotent.
   Optional `on-render` is a zero-arg fn called whenever this expression is
   realized."
  ([js]
   (if (instance? RawExpr js) js (->RawExpr js nil)))
  ([js on-render]
   (if (instance? RawExpr js)
     (->RawExpr (:js js) (combine-callbacks (:on-render js) on-render))
     (->RawExpr js on-render))))

;; Datastar splits a value at each `;` unless it starts with `return` (datastar#1215).
(extend-protocol c/AttributeValue
  RawExpr
  (append-attribute-fragment-to [this sb attr-name]
    (when-let [f (:on-render this)] (f))
    (c/append-attribute-fragment-to (str "return (" (:js this) ")") sb attr-name)))
