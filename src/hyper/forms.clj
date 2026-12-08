(ns ^:no-doc hyper.forms
  "The form-1/2/3 ladder shared by pages and render middleware
   (`hyper.lifecycle`) and by views (`hyper.subview`): the form-3 `View`
   record, and resolving which form a call returned."
  (:require [hyper.context :as context]
            [taoensso.telemere :as t]))

(defrecord View [mount render unmount])

(defn view
  "Construct a form-3 `View` from a map.

   Keys:
   - :render  (required) called with the value returned by `:mount` (nil when
              there is no `:mount`) followed by the page's `req` or the
              view's arguments.
   - :mount   (optional) `(fn [] -> resource)`.  Runs once when the view
              mounts.  Its return value is the resource threaded into
              `:render` and `:unmount`.
   - :unmount (optional) `(fn [resource] -> any)`.  Runs once when the view
              unmounts.

   A `View` is a distinct record type — not a bare map — so dispatch can tell
   it apart unambiguously from a hiccup vector, a form-2 render fn, or a Ring
   response map."
  [{:keys [mount render unmount] :as spec}]
  (when-not (ifn? render)
    (throw (ex-info "hyper.lifecycle/view requires a :render function"
                    {:spec spec})))
  (->View mount render unmount))

(defn view?
  "True when x is a form-3 `View`."
  [x]
  (instance? View x))

(defn run-mount
  "Run a form-3 :mount (if any) with effects allowed (guard disabled),
   returning the resource value threaded into render/unmount."
  [^View v]
  (binding [context/*render-guard* nil]
    (when-let [m (:mount v)] (m))))

(defn run-unmount!
  "Run a stored view's :unmount (form-3 only) on its :resource, with effects
   allowed.  Swallows and logs exceptions so teardown never breaks a render
   or disconnect cleanup."
  [stored]
  (when-let [u (:unmount stored)]
    (binding [context/*render-guard* nil]
      (try
        (u (:resource stored))
        (catch Throwable e
          (t/error! {:id :hyper.error/view-unmount} e))))))

(defn action-count
  "The active render's action position counter, or nil outside a render."
  []
  (some-> context/*action-idx* deref))

(defn setup-actions
  "How many action positions setup took: the counter's advance from
   `before`, or 0 outside a render."
  [before]
  (if-let [after (action-count)] (- after (or before after)) 0))

(defn skip-setup-actions!
  "Advance the action counter past the positions `stored`'s setup took when
   it mounted.  Actions get positional ids, so a later render of a form-2/3
   render fn, which runs without its setup, numbers its actions as the first
   render did instead of reusing the ids of the setup's actions."
  [stored]
  (let [n (:setup-actions stored 0)]
    (when (and (pos? n) context/*action-idx*)
      (swap! context/*action-idx* + n))))

(defn resolve-form
  "Call `call` (a thunk invoking a form-1/2/3 producer) under a fresh deferred
   render guard and resolve what it returned:

   - a `View` (form-3): its :mount runs; returns `{:form :form-3 :resource r
     :unmount u :render-fn (fn [& args] (apply render r args))}`;
   - a fn (form-2): returns `{:form :form-2 :render-fn f}`;
   - anything else (form-1): the call was the render, so its guard events
     are forwarded to the ambient guard; returns `{:form :form-1 :body raw}`.

   Form-2 setup and form-3 :mount effects are legal (their guard events are
   discarded).  For form-2/3, `:setup-actions` is the number of action
   positions setup took (see `skip-setup-actions!`)."
  [call]
  (let [before            (action-count)
        [raw local-guard] (context/run-with-deferred-guard call)
        setup-n           (setup-actions before)]
    (cond
      (view? raw)
      (let [resource (run-mount raw)
            render   (:render raw)]
        {:form          :form-3
         :setup-actions (setup-actions before)
         :resource      resource
         :unmount       (:unmount raw)
         :render-fn     (fn [& args] (apply render resource args))})

      (fn? raw)
      {:form :form-2 :render-fn raw :setup-actions setup-n}

      :else
      (do
        (context/forward-guard-events! local-guard)
        {:form :form-1 :body raw}))))
