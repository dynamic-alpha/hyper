(ns ^:no-doc hyper.server
  "HTTP server, routing, and middleware.

   Provides Ring handler creation for hyper applications."
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string]
            [dev.onionpancakes.chassis.core :as c]
            [hyper.actions :as actions]
            [hyper.brotli :as br]
            [hyper.component :as component]
            [hyper.component.bundle :as component.bundle]
            [hyper.context :as context]
            [hyper.effects :as effects]
            [hyper.expr :as expr]
            [hyper.lifecycle :as lifecycle]
            [hyper.render :as render]
            [hyper.render.error :as render.error]
            [hyper.render.queue :as rq]
            [hyper.ring.middleware :as h.ring.middleware]
            [hyper.routes :as routes]
            [hyper.signal :as signal]
            [hyper.state :as state]
            [hyper.subview :as subview]
            [hyper.uploads :as uploads]
            [hyper.utils :as utils]
            [hyper.watch :as watch]
            [reitit.coercion :as coercion]
            [reitit.core :as reitit]
            [reitit.ring :as ring]
            [reitit.ring.coercion :as ring-coercion]
            [ring.adapter.jetty9 :as jetty]
            [ring.core.protocols :as ring-protocols]
            [ring.middleware.content-type :as content-type]
            [ring.middleware.cookies :as cookies]
            [ring.middleware.file :as file]
            [ring.middleware.keyword-params :as keyword-params]
            [ring.middleware.multipart-params :as multipart-params]
            [ring.middleware.multipart-params.temp-file :as temp-file]
            [ring.middleware.not-modified :as not-modified]
            [ring.middleware.params :as params]
            [ring.middleware.resource :as resource]
            [ring.util.response :as ring-response]
            [taoensso.telemere :as t]))

;; ---------------------------------------------------------------------------
;; Per-tab renderer thread
;; ---------------------------------------------------------------------------

(def ^:private default-render-throttle-ms
  "Minimum interval between renders for a single tab (~60fps)."
  16)

(def ^:private default-disconnect-grace-ms
  "How long a tab's state, subviews, watchers, and background workers are kept
   alive after its SSE connection drops, so a reconnect within the window
   re-attaches a fresh renderer instead of rebuilding from scratch.  Default
   3 minutes."
  (* 3 60 1000))

(def ^:private default-heartbeat-ms
  "How often an idle SSE connection emits a keepalive comment.  Kept under the
   ~30-60s idle timeout common to reverse proxies so connections aren't culled
   mid-stream; also surfaces dead/half-open channels on the next write.  Default
   25 seconds."
  25000)

;; ---------------------------------------------------------------------------
;; Stable per-tab render triggers
;; ---------------------------------------------------------------------------
;;
;; Watchers (the app-state watcher) and subview watches capture a render
;; trigger when they are installed.  To survive a reconnect — where the old
;; renderer (and its render queue) is replaced by a new one — these triggers
;; must NOT close over a specific queue.  Instead they indirect through
;; app-state to the *current* renderer's queue, so a watch installed during
;; one connection drives whatever renderer is attached now.  When no renderer
;; is attached (during the disconnect grace window) the trigger is a no-op;
;; accumulated state is reflected by the full render the next renderer runs on
;; re-attach.

(defn- tab-trigger-render!
  "A stable zero-arg full-render trigger for a tab: enqueues onto whichever
   renderer is currently attached, or no-ops when detached."
  [app-state* tab-id]
  (fn []
    (when-let [q (get-in @app-state* [:tabs tab-id :renderer :render-queue])]
      (rq/enqueue-full-render! q))))

(defn- tab-trigger-partial!
  "A stable one-arg partial-render trigger for a tab: enqueues a targeted
   re-render for `component-id` onto the currently attached renderer, or
   no-ops when detached."
  [app-state* tab-id]
  (fn [component-id]
    (when-let [q (get-in @app-state* [:tabs tab-id :renderer :render-queue])]
      (rq/enqueue-partial! q component-id))))

(defn- tab-trigger-signal-patch!
  "Return a stable zero-arg fn that enqueues a signal-patch event on whatever
   renderer is currently attached to `tab-id` (no-op while detached)."
  [app-state* tab-id]
  (fn []
    (when-let [q (get-in @app-state* [:tabs tab-id :renderer :render-queue])]
      (rq/enqueue-signal-patch! q))))

(defn- send-sse!
  "Compress (when br-stream is non-nil) and write an SSE payload to the response
   output stream, flushing so the client sees the event immediately.
   Returns true when written, false when the connection is closed (the write or
   flush throws an IOException — e.g. Jetty's EofException on client disconnect)."
  [^java.io.OutputStream os br-out br-stream sse-payload]
  (try
    (let [^bytes payload (if br-stream
                           (br/compress-stream br-out br-stream sse-payload)
                           (.getBytes ^String sse-payload "UTF-8"))]
      (.write os payload)
      (.flush os)
      true)
    (catch java.io.IOException _ false)))

(defn- handle-partial-render
  "Render only the dirty reactive components and send targeted fragments.
   Returns true/nil on success, false when the connection is closed."
  [app-state* tab-id dirty-ids os br-out br-stream]
  (let [fragments (keep (fn [component-id]
                          (subview/partial-render app-state* tab-id component-id))
                        (subview/dedup-dirty-ids app-state* tab-id dirty-ids))]
    (when (seq fragments)
      (send-sse! os br-out br-stream
                 (render/format-datastar-fragments fragments)))))

(defn- handle-ring-redirect
  "Convert a 3xx Ring redirect response into a client-side window.location
   redirect over SSE.  Throws for non-redirect Ring responses."
  [render-result tab-id os br-out br-stream]
  (let [status   (:status render-result)
        location (get-in render-result [:headers "Location"])]
    (if (and (<= 300 status 399) location)
      (let [js (str "window.location.href='" (utils/escape-js-string location) "'")]
        (send-sse! os br-out br-stream
                   (effects/format-execute-script-event js)))
      (throw (ex-info
               (str "Render middleware returned a Ring response over SSE that cannot "
                    "be delivered to the client. Only 3xx redirects with a Location "
                    "header are supported during SSE re-renders.")
               {:status  status
                :headers (:headers render-result)
                :tab-id  tab-id})))))

(def ^:private squint-core-sha
  (delay
    (.formatHex (java.util.HexFormat/of)
                (.digest (java.security.MessageDigest/getInstance "SHA-256")
                         (.getBytes ^String (slurp (io/resource "squint/core.js")) "UTF-8")))))

(defn- used-core-vars
  "Returns the munged squint core names that h/expr output and defc components use."
  []
  (into (set @expr/core-vars*) (component.bundle/core-vars)))

(defn- squint-core-version
  "Returns a version string for the squint core that /hyper/squint-core.js serves.
   The version changes if the served JS changes."
  [app-state*]
  (if (:tree-shake? @app-state*)
    (Integer/toHexString (hash [@squint-core-sha (used-core-vars)]))
    (subs @squint-core-sha 0 12)))

(defn- send-render-error!
  "Last-resort SSE error delivery when rendering throws outside render-tab's
   own boundary (e.g. a partial render failure or an invalid Ring response
   over SSE).  Invokes `:render-error` (falling back to minimal), records any
   actions the error page declares, marks the tab as errored with coarse
   cursor tracking, wires any unwired watches without sweeping existing ones,
   and sends the error fragment plus `endNavigation()` so the client never
   stays stuck in a navigating state."
  [app-state* session-id tab-id error trigger-render! enqueue-partial! os br-out br-stream]
  (try
    (let [tab             (get-in @app-state* [:tabs tab-id])
          router          (get @app-state* :router)
          route           (:route tab)
          url             (when route (routes/route-url router route))
          req             (context/context-request app-state* tab-id session-id)
          render-error-fn (get @app-state* :render-error)
          actions*        (atom {})
          body-html       (binding [context/*request*          req
                                    context/*action-idx*       (atom 0)
                                    context/*rendered-actions* actions*]
                            (render/render-error-html render-error-fn error req))
          render-info     {:html body-html :actions @actions*}
          state           (swap! app-state*
                                 (fn [s]
                                   (if (contains? (:tabs s) tab-id)
                                     (update-in s [:tabs tab-id]
                                                (fn [t]
                                                  (-> t
                                                      (assoc :page-cursor-paths nil
                                                             :render-error?     true)
                                                      (update :renders actions/record-render-in render-info))))
                                     s)))
          render-version  (get-in state [:tabs tab-id :renders :page :version])
          div-attrs       (cond-> {:id "hyper-app"}
                            url            (assoc :data-hyper-url url)
                            render-version (assoc :data-hyper-render-version render-version))
          body-event      (render/format-datastar-fragment
                            (c/html [:div div-attrs (c/raw body-html)]))
          clear-nav-event (effects/format-execute-script-event "window.hyper.endNavigation()")]
      (subview/setup-new-watches! app-state* tab-id trigger-render! enqueue-partial!)
      (send-sse! os br-out br-stream (str body-event clear-nav-event)))
    (catch Throwable e2
      (t/error! {:id   :hyper.error/renderer
                 :msg  "Failed to send render-error fragment over SSE"
                 :data {:hyper/tab-id tab-id}}
                e2)
      nil)))

(defn- handle-full-render
  "Perform a full page render and send the assembled SSE events (head update,
   body fragment, signal patches).  Sweeps stale actions/reactive components
   and wires up watches for new reactive components.

   `known-signals` is what the client already holds (last sent merged with
   client-reported; nil on first render) — only patches beyond it are sent.
   Returns true/nil on success, false when the connection is closed."
  [app-state* session-id tab-id sig-patches known-signals
   trigger-render! enqueue-partial! os br-out br-stream]
  (when-let [render-result (render/render-tab app-state* session-id tab-id)]
    (if (:status render-result)
      ;; Ring response passthrough (e.g. redirect from render middleware)
      (handle-ring-redirect render-result tab-id os br-out br-stream)
      ;; Normal render — assemble and send SSE payload
      (let [{:keys [title head-html body-html url
                    declared-signals
                    registered-subview-ids render-version
                    errored? mount-changed?]}             render-result]
        ;; Sweep stale render-scoped subviews (reactive regions / views).
        ;; On a same-mount error, skip sweeping so existing watches stay alive
        ;; and can trigger a full re-render to recover the page.  On a mount
        ;; change (navigation), still sweep the previous route's render-scoped
        ;; subviews so old watches do not linger.
        (when (or (not errored?) mount-changed?)
          (subview/sweep-stale! app-state* tab-id registered-subview-ids))
        ;; Safety net: wire any subview still without watches.  Normally a
        ;; no-op — subviews from the HTTP render are wired at connect (see
        ;; run-sse-loop!), and those registered during an SSE render by
        ;; render-tab's wire-subviews! (render-scoped) or register-subview!
        ;; (mount-scoped).
        (subview/setup-new-watches! app-state* tab-id trigger-render! enqueue-partial!)
        (let [head-event      (render/format-head-update title head-html)
              sig-attrs       (signal/format-signal-attrs declared-signals)
              div-attrs       (cond-> {:id "hyper-app"}
                                (:tree-shake? @app-state*) (assoc :data-hyper-squint-version (squint-core-version app-state*))
                                url            (assoc :data-hyper-url url)
                                render-version (assoc :data-hyper-render-version render-version)
                                sig-attrs      (merge sig-attrs))
              wrapped-html    (c/html [:div div-attrs (c/raw body-html)])
              body-event      (render/format-datastar-fragment wrapped-html)
              ;; Keep only patches that add information beyond the body
              ;; fragment's __ifmissing declarations, so Datastar retains
              ;; client-side state it builds from the DOM (e.g. checkbox-array
              ;; signals, issue #44).
              sig-patches     (signal/drop-ifmissing-covered-patches
                                sig-patches declared-signals known-signals)
              sig-event       (when (seq sig-patches)
                                (signal/format-patch-signals-event sig-patches))
              ;; Always clear navigating?* on an error render even if
              ;; data-hyper-url did not change.
              clear-nav-event (when errored?
                                (effects/format-execute-script-event "window.hyper.endNavigation()"))
              sse-payload     (str head-event body-event sig-event clear-nav-event)]
          (send-sse! os br-out br-stream sse-payload))))))

(defn- send-pending-scripts!
  "Send drained scripts over SSE.
   Returns true/nil on success, false when the connection is closed."
  [scripts tab-id os br-out br-stream]
  (try
    (when (seq scripts)
      (send-sse! os br-out br-stream
                 (apply str (map effects/format-execute-script-event scripts))))
    (catch Throwable e
      (t/error! {:id   :hyper.error/renderer-scripts
                 :msg  "Error while sending pending scripts"
                 :data {:hyper/tab-id tab-id}}
                e)
      nil)))

(defn- drain-client-signals!
  "Atomically remove and return this tab's client-reported signals together
   with its current signal state, numbered as the next patch (see
   `signal/advance-seq`).  Returns [client-reported current-signals]."
  [app-state* tab-id]
  ;; Consumed, not kept — a stale report must not suppress a later server
  ;; write back to the same value.
  (let [[old new] (swap-vals! app-state*
                              (fn [state]
                                (if (contains? (:tabs state) tab-id)
                                  (update-in state [:tabs tab-id]
                                             #(-> % (dissoc :client-signals) signal/advance-seq))
                                  state)))
        tab       (get-in new [:tabs tab-id])]
    [(get-in old [:tabs tab-id :client-signals])
     (when-let [signals (:signals tab)]
       (signal/with-seq tab signals))]))

(defn- -renderer-loop!
  "Render loop for a single tab, run inside the SSE response's
   `write-body-to-stream` on a (virtual) Jetty thread.

   Owns the response `OutputStream` and (optional) streaming brotli state,
   guaranteeing single-writer semantics by construction.

   Blocks on the render queue until events are available, drains them into
   a consistent batch, then renders and writes.  The queue replaces the
   previous Semaphore + atoms approach, eliminating all shared mutable state.
   Exits when a :shutdown event is received, after sending the scripts queued
   with it, after the render and scripts of a batch with a :close event, or
   when the connection closes (a write throws, so `send-sse!` returns
   false).  Each render is of the tab's current session.

   The SSE response headers are set by `sse-events-handler` on the response
   map; here we only write the body (connected event, then render payloads)."
  [app-state* session-id tab-id ^java.io.OutputStream os br-quality
   render-queue]
  (let [br-out           (when br-quality (br/byte-array-out-stream))
        br-stream        (when br-out (br/compress-out-stream br-out :window-size 18 :quality br-quality))
        throttle-ms      (long (or (get @app-state* :render-throttle-ms)
                                   default-render-throttle-ms))
        ;; Heartbeat keepalive interval (ms).  nil / non-positive disables it,
        ;; restoring the plain blocking drain.
        heartbeat-ms     (let [hb (get @app-state* :heartbeat-ms default-heartbeat-ms)]
                           (when (and hb (pos? (long hb))) (long hb)))
        ;; The same stable triggers subview watches were wired with — resolved
        ;; from the renderer published before this loop runs.
        renderer         (get-in @app-state* [:tabs tab-id :renderer])
        enqueue-partial! (:trigger-partial! renderer)
        trigger-render!  (:trigger-render! renderer)]
    (try
      ;; Write the connected event as the first chunk of the SSE body.
      (let [connected-msg (render/format-connected-event tab-id)
            sent?         (send-sse! os br-out br-stream connected-msg)]
        (when sent?
          ;; Main render loop — tracks the last-sent signal snapshot so
          ;; we only emit datastar-patch-signals for actual changes.
          (loop [last-sent-signals nil]
            (let [{:keys [idle? shutdown? close? full-render? signal-patch? dirty-ids
                          scripts-before-render scripts]}
                  (if heartbeat-ms
                    (rq/drain! render-queue heartbeat-ms)
                    (rq/drain! render-queue))]
              (cond
                ;; A tab torn down right after a script was queued for it (the
                ;; reconnect of a session's end) still gets the script.
                shutdown?
                (do (send-pending-scripts! (into scripts-before-render scripts) tab-id
                                           os br-out br-stream)
                    nil)

                ;; No events within the heartbeat window — send a keepalive.
                ;; The write keeps idle connections warm through proxies and
                ;; surfaces a dead/half-open connection (send-sse! returns
                ;; false), which exits the loop -> detach -> grace window.
                idle?
                (let [sent? (send-sse! os br-out br-stream (render/format-heartbeat))]
                  (when-not (false? sent?)
                    (recur last-sent-signals)))

                ;; Scripts enqueued ahead of a render (e.g. effects/navigate!
                ;; marking a navigation pending) go out before rendering, so
                ;; the client sees them while a slow render is computed.
                (false? (send-pending-scripts! scripts-before-render tab-id
                                               os br-out br-stream))
                nil

                :else
                (let [[client-reported
                       current-signals]  (drain-client-signals! app-state* tab-id)
                      ;; Diff against what the client already holds (last sent
                      ;; + client-reported) so round-trips aren't echoed back.
                      known-signals      (if client-reported
                                           (merge last-sent-signals client-reported)
                                           last-sent-signals)
                      sig-patches        (when (and current-signals
                                                    (not= current-signals known-signals))
                                           (signal/changed-signals known-signals current-signals))
                      current-session-id (get-in @app-state* [:tabs tab-id :session-id] session-id)
                      ;; When the page is currently showing an error view, region
                      ;; anchors (#r_.../#v_...) are absent from the DOM — escalate
                      ;; any partial trigger from a kept watch to a full render so
                      ;; the page can recover.
                      in-error?          (boolean (get-in @app-state* [:tabs tab-id :render-error?]))
                      sent?              (try
                                           (cond
                                             (and (seq dirty-ids) (not full-render?) (not in-error?))
                                             (let [ok? (handle-partial-render app-state* tab-id dirty-ids
                                                                              os br-out br-stream)]
                                               (if (and (not (false? ok?)) (seq sig-patches))
                                                 (send-sse! os br-out br-stream
                                                            (signal/format-patch-signals-event sig-patches))
                                                 ok?))

                                             (and signal-patch? (not full-render?) (empty? dirty-ids))
                                             (when (seq sig-patches)
                                               (send-sse! os br-out br-stream
                                                          (signal/format-patch-signals-event sig-patches)))

                                             :else
                                             (handle-full-render app-state*
                                                                 current-session-id
                                                                 tab-id sig-patches
                                                                 known-signals
                                                                 trigger-render! enqueue-partial!
                                                                 os br-out br-stream))
                                           (catch Throwable e
                                             (when (lifecycle/fatal-error? e) (throw e))
                                             (t/error! {:id   :hyper.error/renderer
                                                        :msg  "Error rendering page"
                                                        :data {:hyper/tab-id tab-id}}
                                                       e)
                                             (send-render-error! app-state* current-session-id tab-id e
                                                                 trigger-render! enqueue-partial!
                                                                 os br-out br-stream)))
                      script-sent?       (send-pending-scripts! scripts tab-id
                                                                os br-out br-stream)]
                  ;; sent? is true (ok), nil (no render-fn or error), false (connection closed)
                  ;; script-sent? follows the same convention
                  (when-not (or (false? sent?) (false? script-sent?) close?)
                    (Thread/sleep throttle-ms)
                    (recur (or current-signals known-signals)))))))))
      (catch Throwable e
        (t/error! {:id   :hyper.error/renderer
                   :msg  "Error rendering page"
                   :data {:hyper/tab-id tab-id}}
                  e))
      (finally
        (br/close-stream br-stream)
        (t/log! {:level :debug
                 :id    :hyper.event/renderer-close
                 :data  {:hyper/tab-id tab-id}
                 :msg   "Tab renderer closed"})))))

(defn- https-request?
  "True when `req` came over HTTPS, directly or through a proxy that says so
   in `X-Forwarded-Proto`."
  [req]
  (or (= :https (:scheme req))
      (some-> (get-in req [:headers "x-forwarded-proto"])
              (clojure.string/split #",")
              first
              clojure.string/trim
              clojure.string/lower-case
              (= "https"))))

(defn- with-session-cookie
  "`response` with the session cookie of `req` set, with a fresh `Max-Age`.
   It is `Secure` when `req` came over HTTPS, unless `:secure` is set."
  [response app-state* req]
  (let [{:keys [name] :as cookie} (:session-cookie @app-state* state/default-session-cookie-opts)]
    (assoc-in response [:cookies name]
              (cond-> (assoc (dissoc cookie :name) :value (:hyper/session-id req))
                (not (contains? cookie :secure)) (assoc :secure (boolean (https-request? req)))))))

(def default-datastar-url
  "The URL pages load the Datastar module from by default."
  "https://cdn.jsdelivr.net/gh/starfederation/datastar@v1.0.5/bundles/datastar.js")

(def ^:private webkit-sse-shim-js
  "Inline JS injected into <head> for WebKit/Safari clients: routes the GET SSE
   render stream through a native EventSource (which does not strand) instead of
   fetch + ReadableStream.  See resources/hyper/webkit_sse_shim.js.  nil if the
   resource is missing (injection is then skipped)."
  (some-> (io/resource "hyper/webkit_sse_shim.js") slurp))

(defn safari-request?
  "True when the request's User-Agent is WebKit-on-Apple (desktop Safari or any
   iOS browser — all of which use WebKit and are affected by the fetch-streaming
   strand), and not a desktop Blink/Gecko browser that merely carries the legacy
   `Safari` token (Chrome, Edge, Opera, Android WebView)."
  [req]
  (let [ua (get-in req [:headers "user-agent"] "")]
    (boolean
      (and (re-find #"Safari/" ua)
           (not (re-find #"Chrome/|Chromium|Edg/|OPR/|Android|SamsungBrowser" ua))))))

(defn cleanup-tab!
  "Clean up all resources for a tab: watchers, reactive components, renderer thread, actions, and state.
   Removes the tab's session too when this was its last tab."
  [app-state* tab-id]
  ;; Teardown runs outside any live request; bind a context so :unmount fns
  ;; resolve cursors, h/env, and h/route.
  (binding [context/*request* (context/teardown-request app-state* tab-id)]
    (watch/remove-watchers! app-state* tab-id)
    ;; teardown-all-components! (-> subview/teardown-all!) tears down every
    ;; subview for the tab, including framework :tab watches and user/route
    ;; :mount watches.
    (subview/teardown-all! app-state* tab-id)
    (lifecycle/teardown-page-view! app-state* tab-id)
    (when-let [stop! (get-in @app-state* [:tabs tab-id :renderer :stop!])]
      (stop!))
    (state/cleanup-tab! app-state* tab-id))
  nil)

(defn detach-tab!
  "Disconnect a tab's renderer/channel while preserving everything else.

   Called when an SSE connection drops.  Unlike `cleanup-tab!`, this is a
   *graceful* disconnect: the renderer loop is stopped (its channel is closed)
   but the tab's cursor state, signals, subviews, watchers, and background
   workers are left intact so a reconnect within the grace window can
   re-attach a fresh renderer.  A `:disconnected-at` timestamp arms the reaper.

   No-op when the tab no longer exists."
  [app-state* tab-id]
  (when (contains? (:tabs @app-state*) tab-id)
    (when-let [stop! (get-in @app-state* [:tabs tab-id :renderer :stop!])]
      (stop!))
    (swap! app-state* (fn [state]
                        (-> state
                            (update-in [:tabs tab-id] dissoc :renderer)
                            (assoc-in [:tabs tab-id :disconnected-at]
                                      (System/currentTimeMillis))))))
  nil)

(defn reap-disconnected-tabs!
  "Fully tear down every tab whose disconnect grace window has elapsed, and
   remove every session that has had no tab for as long.

   A tab is eligible when it carries a `:disconnected-at` stamp older than the
   configured `:disconnect-grace-ms` (default 3 minutes) and has no stream
   attached.  A tab is stamped when its stream drops, and when its page is
   served without a stream attached.  Connecting clears the stamp, so a tab
   that came back is never reaped.  Eligible tabs are taken out of their
   sessions at once, so a stream connecting later is refused rather than
   attached to a tab being torn down.  A session is removed with its last
   tab.

   A session is eligible when it has no tab and carries a `:tabless-at` stamp
   as old, such as a session rotated from a route whose redirect the browser
   never followed.  A tab joining the session clears the stamp.

   `now` is the current epoch-millis (injectable for testing)."
  [app-state* now]
  (let [grace-ms (long (get @app-state* :disconnect-grace-ms
                            default-disconnect-grace-ms))
        eligible (fn [state]
                   (for [[tab-id tab] (:tabs state)
                         :let         [disconnected-at (:disconnected-at tab)]
                         :when        (and disconnected-at
                                           (>= (- now disconnected-at) grace-ms)
                                           (nil? (:renderer tab)))]
                     tab-id))
        ;; The session entry stays until its last tab's teardown is done, so
        ;; :unmount fns still see its data.
        unlink   (fn [state tab-id]
                   (let [session-id (get-in state [:tabs tab-id :session-id])]
                     (cond-> state
                       (contains? (:sessions state) session-id)
                       (update-in [:sessions session-id]
                                  (fn [session]
                                    (let [session (update session :tabs disj tab-id)]
                                      (cond-> session
                                        (empty? (:tabs session)) (assoc :tabless-at now))))))))
        [before] (swap-vals! app-state* #(reduce unlink % (eligible %)))]
    (doseq [tab-id (eligible before)]
      (t/log! {:level :info
               :id    :hyper.event/tab-reap
               :data  {:hyper/tab-id tab-id}
               :msg   "Reaping disconnected tab after grace period"})
      (cleanup-tab! app-state* tab-id))
    (swap! app-state* update :sessions
           (fn [sessions]
             (reduce-kv (fn [sessions session-id {:keys [tabs tabless-at]}]
                          (if (and tabless-at
                                   (empty? tabs)
                                   (>= (- now tabless-at) grace-ms))
                            (dissoc sessions session-id)
                            sessions))
                        sessions
                        sessions)))
    nil))

(declare expire-cookie-tokens!)

(defn- start-reaper!
  "Start a background virtual thread that periodically reaps tabs whose
   disconnect grace window has elapsed, and expired cookie tokens (see
   `expire-cookie-tokens!`).  Returns a handle with a :stop! fn."
  [app-state*]
  (let [grace-ms (long (get @app-state* :disconnect-grace-ms
                            default-disconnect-grace-ms))
        interval (-> grace-ms (quot 4) (max 500) (min 30000))
        running? (atom true)
        thread   (Thread/startVirtualThread
                   (fn []
                     (while @running?
                       (try
                         (Thread/sleep (long interval))
                         (reap-disconnected-tabs! app-state* (System/currentTimeMillis))
                         (expire-cookie-tokens! app-state* (System/currentTimeMillis))
                         (catch InterruptedException _
                           (reset! running? false))
                         (catch Throwable e
                           (t/error! {:id  :hyper.error/reaper
                                      :msg "Error reaping disconnected tabs"}
                                     e))))))]
    {:stop! (fn []
              (reset! running? false)
              (.interrupt ^Thread thread))}))

(defn- deliver-scripts!
  "Send `scripts` down the event stream of tab `tab-id`, or keep them on the
   tab until a stream attaches when it has none.  Nothing is sent when the
   tab is gone."
  [app-state* tab-id scripts]
  (when (seq scripts)
    ;; One swap, so a stream attaching meanwhile either takes the scripts or
    ;; is seen here.
    (let [[state] (swap-vals! app-state*
                              (fn [state]
                                (if (and (contains? (:tabs state) tab-id)
                                         (nil? (get-in state [:tabs tab-id :renderer])))
                                  (update-in state [:tabs tab-id :queued-scripts] (fnil into []) scripts)
                                  state)))]
      (when-let [enqueue-scripts! (get-in state [:tabs tab-id :renderer :enqueue-scripts!])]
        (enqueue-scripts! scripts))))
  nil)

(defn- run-sse-loop!
  "Run a tab's SSE render loop on the response output stream, for the lifetime
   of the connection.  Invoked from the SSE response's `write-body-to-stream`
   (a virtual Jetty thread), it folds together what used to be http-kit's
   `:on-open` setup, the renderer thread, and `:on-close` teardown:

   1. Publishes a renderer handle (with its render queue) under
      `[:tabs tab-id :renderer]` BEFORE the loop runs, so the stable render
      triggers can resolve its queue immediately, and queues the scripts kept
      for the tab while it had no stream.  Returns at once instead
      when the tab is no longer in session `session-id`.
   2. On the first connection for a tab, wires reactivity once (user/route
      watchers + framework :tab subviews); a reconnect within the grace window
      re-attaches a renderer without rebuilding reactivity.
   3. Runs the blocking render loop (cheap on a virtual thread).
   4. On exit — a genuine disconnect (a write threw) or shutdown — detaches the
      tab, unless a newer connection already took over its renderer (guarded by
      `conn-id`).

   `conn-id` uniquely identifies this connection so a stale half-open
   connection can't detach a tab whose renderer a newer one already replaced.
   The renderer's `:stopped` promise is delivered once the loop has exited."
  [app-state* session-id tab-id ^java.io.OutputStream os br-quality conn-id]
  (let [;; A tab whose SSE watchers were already set up is a reconnect: its
        ;; state/subviews/workers survived the disconnect grace window, so we
        ;; only re-attach a renderer rather than rebuild reactivity.
        reconnect?      (boolean (get-in @app-state* [:tabs tab-id :connection-initialized?]))
        render-queue    (rq/make-queue)
        renderer        {:trigger-render!  (tab-trigger-render! app-state* tab-id)
                         :trigger-partial! (tab-trigger-partial! app-state* tab-id)
                         :enqueue-scripts! #(rq/enqueue-scripts! render-queue %)
                         :stop!            #(rq/enqueue-shutdown! render-queue)
                         :stopped          (promise)
                         :render-queue     render-queue
                         :conn-id          conn-id
                         :thread           (Thread/currentThread)}
        trigger-render! (:trigger-render! renderer)]
    ;; Take over from any stale/half-open renderer still attached (a new
    ;; connection opened before the old one's body write unwound).
    (when-let [stop! (get-in @app-state* [:tabs tab-id :renderer :stop!])]
      (stop!))
    ;; Publish the renderer (with its queue) before wiring watches so the
    ;; stable triggers and setup-new-watches! resolve it.  Only while the tab
    ;; is in its session: the session may have been ended, rotated or reaped
    ;; since the stream was let in, and a stream must not bring it back.
    ;; The scripts kept for the tab while it had no stream go out first.
    (let [[before after] (swap-vals! app-state*
                                     (fn [state]
                                       (cond-> state
                                         (contains? (get-in state [:sessions session-id :tabs]) tab-id)
                                         (-> (assoc-in [:tabs tab-id :renderer] renderer)
                                             (update-in [:tabs tab-id] dissoc :queued-scripts)))))]
      (when (identical? renderer (get-in after [:tabs tab-id :renderer]))
        (rq/enqueue-scripts! render-queue (get-in before [:tabs tab-id :queued-scripts]))))
    (if-not (identical? renderer (get-in @app-state* [:tabs tab-id :renderer]))
      (deliver (:stopped renderer) true)
      (do
        ;; Clear any pending disconnect — we're attached again.
        (swap! app-state* update-in [:tabs tab-id] dissoc :disconnected-at)
        (if reconnect?
          (t/log! {:level :info
                   :id    :hyper.event/tab-reconnect
                   :data  {:hyper/tab-id tab-id}
                   :msg   "Tab reconnected within grace window"})
          ;; First connection for this tab: wire reactivity once.  Stable triggers
          ;; (resolved from app-state) keep these watches driving whatever renderer
          ;; is attached later.
          (do
            (swap! app-state* assoc-in [:tabs tab-id :connection-initialized?] true)
            (watch/setup-watchers! app-state* tab-id trigger-render!
                                   (tab-trigger-signal-patch! app-state* tab-id))
            ;; Framework watches as :tab-scoped subviews — set up once at connect,
            ;; survive navigation, torn down on full disconnect:
            ;; - routes/head Vars: re-defs trigger re-renders for all tabs
            ;; - component registry: REPL redefinition hot-swaps the client-components
            ;;   bundle over SSE (the head update carries the new content-hashed URL).
            (let [{:keys [head]} @app-state*]
              (doseq [source (cond-> [component/registry*]
                               (var? head) (conj head))]
                (subview/register-watch! app-state* tab-id source :tab)))))
        ;; Wire subviews registered while the tab had no renderer (an h/watch!
        ;; in the HTTP render's form-2 setup, regions drawn by it) before the
        ;; first SSE render, so a write while that render runs is caught.
        ;; A form-2 watch is not registered again, and a :full watch has no
        ;; dep values to catch up from, so wiring it only after the render
        ;; would miss such a write.
        (subview/setup-new-watches! app-state* tab-id trigger-render!
                                    (:trigger-partial! renderer))
        ;; Kick the initial full render, then run the loop until shutdown/disconnect.
        (rq/enqueue-full-render! render-queue)
        (try
          (-renderer-loop! app-state* session-id tab-id os br-quality render-queue)
          (finally
            ;; Only the connection that is currently attached may detach the tab —
            ;; a stale half-open connection whose renderer was already replaced by a
            ;; newer one must not tear it down.
            (when (= conn-id (get-in @app-state* [:tabs tab-id :renderer :conn-id]))
              (t/log! {:level :info
                       :id    :hyper.event/tab-disconnect
                       :data  {:hyper/tab-id tab-id}
                       :msg   "Tab disconnected — starting grace window"})
              (detach-tab! app-state* tab-id))
            (deliver (:stopped renderer) true)))))))

(def ^:private unknown-tab-response
  {:status  404
   :headers {"Content-Type" "application/json"}
   :body    "{\"error\": \"Unknown tab\"}"})

(defn- tab-in-session?
  "True when tab `tab-id` exists and belongs to the session of `req`."
  [app-state* req tab-id]
  (let [session-id (get-in @app-state* [:tabs tab-id :session-id])]
    (and (some? session-id)
         (= session-id (:hyper/session-id req)))))

(def ^:private reconnect-js
  "The script that has a tab's page reconnect its event stream (see
   `hyper.reconnect` in `hyper-scripts`)."
  "window.hyper.reconnect()")

(defn- reconnect-tabs!
  "Close the open event streams of tabs `tab-ids`, each after a render of
   its tab and `reconnect-js`.  A tab is kept as when its connection drops
   (see `detach-tab!`)."
  [app-state* tab-ids]
  (doseq [tab-id tab-ids
          :let   [renderer (get-in @app-state* [:tabs tab-id :renderer])
                  [before] (when renderer
                             (swap-vals! app-state*
                                         (fn [state]
                                           (cond-> state
                                             (identical? renderer (get-in state [:tabs tab-id :renderer]))
                                             (-> (update-in [:tabs tab-id] dissoc :renderer)
                                                 (assoc-in [:tabs tab-id :disconnected-at]
                                                           (System/currentTimeMillis)))))))]
          :when  (and renderer (identical? renderer (get-in before [:tabs tab-id :renderer])))]
    ;; The render gives the page actions of the tab's session as it is now,
    ;; for clicks before the page reconnects.
    (let [queue (:render-queue renderer)]
      (rq/enqueue-full-render! queue)
      (rq/enqueue-scripts! queue [reconnect-js])
      (rq/enqueue-close! queue))))

(defn- remove-tabs!
  "Remove tabs `tab-ids`, closing those that were open in `state` with
   `reconnect-js`, or with their scripts in `scripts-by-tab` (or in a delay
   there), then remove session `session-id` unless a tab is in it."
  [app-state* state session-id tab-ids scripts-by-tab]
  (let [renderers (keep #(when-let [renderer (get-in state [:tabs % :renderer])]
                           [% renderer])
                        tab-ids)
        deadline  (+ (System/currentTimeMillis) 5000)]
    ;; A renderer sends the scripts queued ahead of its shutdown.
    (doseq [[t {:keys [enqueue-scripts! stop!]}] renderers]
      (when enqueue-scripts!
        (enqueue-scripts! (force (get scripts-by-tab t [reconnect-js]))))
      (when stop! (stop!)))
    ;; A render still running would write its tab back after the teardown.
    (doseq [[_ {:keys [stopped]}] renderers
            :when                 stopped]
      (deref stopped (max 0 (- deadline (System/currentTimeMillis))) nil))
    (doseq [t tab-ids]
      (cleanup-tab! app-state* t))
    ;; A render or teardown since the session's removal may have written it back.
    (swap! app-state* (fn [state]
                        (cond-> state
                          (empty? (get-in state [:sessions session-id :tabs]))
                          (update :sessions dissoc session-id))))))

(defn end-session!
  "End session `session-id`: remove it, then remove its tabs, whose open
   streams close having their pages reconnect, or with the scripts in
   `scripts-by-tab` for a tab there (see `remove-tabs!`).  Returns whether
   the session existed."
  ([app-state* session-id] (end-session! app-state* session-id {}))
  ([app-state* session-id scripts-by-tab]
   (let [;; Removed first, so a page that reloads starts afresh.
         [state] (swap-vals! app-state* update :sessions dissoc session-id)]
     (when (contains? (:sessions state) session-id)
       (remove-tabs! app-state* state session-id
                     (get-in state [:sessions session-id :tabs])
                     scripts-by-tab)
       true))))

(defn- end-tab-session!
  "End the session of tab `tab-id`, as `end-session!` does."
  ([app-state* tab-id] (end-tab-session! app-state* tab-id {}))
  ([app-state* tab-id scripts-by-tab]
   (end-session! app-state* (get-in @app-state* [:tabs tab-id :session-id]) scripts-by-tab)))

(defn rotate-session!
  "Give session `session-id` a new id, keeping its data and its tabs.
   Returns `{:new-id id :reconnect! f}`, where `f` closes the open streams
   of the session's tabs, having their pages reconnect (see
   `reconnect-tabs!`), or nil when the session is gone.  A session without
   tabs is stamped `:tabless-at` (see `reap-disconnected-tabs!`)."
  [app-state* session-id]
  (let [new-id  (state/generate-session-id)
        now     (System/currentTimeMillis)
        ;; One swap, so no tab is ever of a session that is gone.
        rotated (swap! app-state*
                       (fn [state]
                         (if-let [session (get-in state [:sessions session-id])]
                           (-> (reduce (fn [state tab-id]
                                         (cond-> state
                                           (contains? (:tabs state) tab-id)
                                           (assoc-in [:tabs tab-id :session-id] new-id)))
                                       state
                                       (:tabs session))
                               (update :sessions dissoc session-id)
                               (assoc-in [:sessions new-id]
                                         (cond-> session
                                           (empty? (:tabs session)) (assoc :tabless-at now))))
                           state)))]
    (when (contains? (:sessions rotated) new-id)
      (let [tab-ids (set (get-in rotated [:sessions new-id :tabs]))]
        {:new-id     new-id
         :reconnect! #(reconnect-tabs! app-state* tab-ids)}))))

(defn- rotate-tab-session!
  "Rotate the session of tab `tab-id`, as `rotate-session!` does."
  [app-state* tab-id]
  (rotate-session! app-state* (get-in @app-state* [:tabs tab-id :session-id])))

(defn with-session-cookie-change
  "`response` to `req` with the session cookie set to `new-id`, or deleted
   when `new-id` is nil."
  [response app-state* req new-id]
  (if new-id
    (with-session-cookie response app-state* (assoc req :hyper/session-id new-id))
    (let [{:keys [name]} (:session-cookie @app-state* state/default-session-cookie-opts)]
      (-> response
          (with-session-cookie app-state* req)
          (update-in [:cookies name] assoc :value "" :max-age 0)))))

(defn then-run
  "`response`, running `f` once its body has been written."
  [response f]
  (let [body (:body response)]
    (assoc response :body (reify ring-protocols/StreamableResponseBody
                            (write-body-to-stream [_ response os]
                              (try
                                (ring-protocols/write-body-to-stream body response os)
                                (finally
                                  (f))))))))

(defn- apply-session-effect
  "`response` after applying session effect `effect` (:end or :rotate, see
   `effects/end-session!` and `effects/rotate-session!`) of an action of tab
   `tab-id` run for `req`, with the session cookie deleted or set to the new
   id.  On rotation the session's open streams are closed, having their
   pages reconnect, once the response's body has been written.  `response`
   as it is when `effect` is nil or the session is gone."
  [response app-state* req tab-id effect]
  (case effect
    nil
    response

    :end
    (if (end-tab-session! app-state* tab-id)
      (with-session-cookie-change response app-state* req nil)
      response)

    :rotate
    (if-let [{:keys [new-id reconnect!]} (rotate-tab-session! app-state* tab-id)]
      ;; The response goes first, so the browser's pages reconnect with the
      ;; new cookie.
      (-> response
          (with-session-cookie-change app-state* req new-id)
          (then-run reconnect!))
      response)))

(def ^:private cookie-token-ttl-ms
  "How long a tab's browser has to collect the cookies kept for it, from the
   latest time the script that collects them can be sent."
  60000)

(defn- generate-cookie-token []
  (let [bytes (byte-array 32)]
    (.nextBytes (java.security.SecureRandom.) bytes)
    (.formatHex (java.util.HexFormat/of) bytes)))

(defn- cookie-script!
  "Keep cookies for tab `tab-id` under a new one-time token, and return a
   script that has the tab's browser collect them, then runs `scripts`.
   `delivery` has the `:cookies` (as in `effects/set-cookie!`), and
   `:session-id` when the session cookie is to be set to it (or deleted, when
   nil)."
  [app-state* tab-id delivery scripts]
  (let [token   (generate-cookie-token)
        state   @app-state*
        tab     (get-in state [:tabs tab-id])
        ;; A tab without a stream gets the script when one attaches, within
        ;; its grace window.
        sent-by (if (:renderer tab)
                  (System/currentTimeMillis)
                  (+ (or (:disconnected-at tab) (System/currentTimeMillis))
                     (long (get state :disconnect-grace-ms default-disconnect-grace-ms))))
        url     (str (:base-path state) "/hyper/cookies?token=" token)
        then-js (when (seq scripts)
                  (-> (json/generate-string (vec scripts))
                      (clojure.string/replace "</" "<\\/")))]
    (swap! app-state* assoc-in [:cookie-tokens token]
           (assoc delivery
                  :tab-id tab-id
                  :expires-at (+ sent-by cookie-token-ttl-ms)))
    ;; Each script runs as its own element, as when sent on its own.
    (str "fetch('" (utils/escape-js-string url) "', {method: 'POST'})"
         ".catch(function (e) { console.error('hyper: cookie request failed', e); })"
         (when then-js
           (str ".then(function () { " then-js ".forEach(function (js) {"
                " var el = document.createElement('script'); el.textContent = js;"
                " document.body.appendChild(el); el.remove(); }); })")))))

(defn expire-cookie-tokens!
  "Remove the cookies kept for tabs whose token expired before `now` (epoch
   millis)."
  [app-state* now]
  (swap! app-state* update :cookie-tokens
         #(into {} (remove (fn [[_ {:keys [expires-at]}]] (< expires-at now))) %))
  nil)

(defn- cookies-handler
  "Handler for the request a tab's browser makes to collect the cookies kept
   for it (see `cookie-script!`): `?token=` names them.  The response sets
   them; a token works once, before it expires, and any other gets a 404."
  [app-state*]
  (fn [req]
    (let [token               (get-in req [:query-params "token"])
          [state]             (swap-vals! app-state* update :cookie-tokens dissoc token)
          {:keys [expires-at]
           :as   delivery}    (get-in state [:cookie-tokens token])]
      (if (and delivery (<= (System/currentTimeMillis) expires-at))
        (cond-> (effects/apply-cookies-to-response {:status 204} delivery)
          (contains? delivery :session-id) (with-session-cookie-change app-state* req (:session-id delivery)))
        {:status  404
         :headers {"Content-Type" "application/json"}
         :body    "{\"error\": \"Unknown token\"}"}))))

(defn- open-tab?
  "Whether `state` holds tab `tab-id` and its session."
  [state tab-id]
  (let [session-id (get-in state [:tabs tab-id :session-id])]
    (and (some? session-id)
         (contains? (:sessions state) session-id))))

(defn- tab-bindings
  "The thread bindings code run in tab `tab-id` outside its requests sees:
   the tab's context and none of the caller's."
  [app-state* tab-id]
  {#'context/*request*       (context/context-request app-state* tab-id)
   #'context/*signals*       nil
   #'context/*action-name*   nil
   #'context/*state-overlay* nil
   #'context/*render-guard*  nil
   #'effects/*pending*       nil})

(defn- tab-selected?
  "Whether `pred` is true in tab `tab-id`, run like a render: its cursor
   writes, including default values, are kept from the app state and
   reported by the render guard.  A `pred` that throws is logged and counts
   as false."
  [app-state* tab-id pred]
  (let [guard   (context/make-guard (get @app-state* :render-guard :warn))
        overlay {:state* (atom @app-state*) :ops* (atom []) :owner (Thread/currentThread)}]
    (try
      (with-bindings (assoc (tab-bindings app-state* tab-id)
                            #'context/*render-guard* guard
                            #'context/*state-overlay* overlay)
        (let [selected? (boolean (pred))]
          ;; A default value is no effect in a render, but is one here.
          (swap! guard update :events into
                 (for [{:keys [kind path]} @(:ops* overlay)
                       :when               (= :init kind)]
                   {:kind :cursor-default :detail (str path)}))
          (context/guard-flush-and-activate!)
          selected?))
      (catch Throwable e
        (t/error! {:id   :hyper.error/run-in-tabs-pred
                   :msg  "Error selecting a tab to run code in"
                   :data {:hyper/tab-id tab-id}}
                  e)
        false))))

(defn- apply-tab-effects!
  "Apply the effects `pending` that code run in tab `tab-id` outside its
   requests emitted: scripts go to the tab (see `deliver-scripts!`), cookies
   through a script that has its browser collect them (see `cookie-script!`)
   before the other scripts run, and the session is ended."
  [app-state* tab-id {:keys [cookies scripts session]}]
  (let [scripts (vec scripts)]
    (if (= :end session)
      (end-tab-session! app-state* tab-id
                        {tab-id (delay [(cookie-script! app-state* tab-id
                                                        {:cookies cookies :session-id nil}
                                                        (conj scripts reconnect-js))])})
      (deliver-scripts! app-state* tab-id
                        (if (seq cookies)
                          [(cookie-script! app-state* tab-id {:cookies cookies} scripts)]
                          scripts)))))

(defn run-in-tabs!
  "Run `f` in each open tab where `pred` is true, or in every open tab when
   `pred` is nil, as `hyper.core/run-in-tabs!` describes.  Returns nil."
  [app-state* pred f]
  (doseq [tab-id (keys (:tabs @app-state*))
          :when  (and (open-tab? @app-state* tab-id)
                      (or (nil? pred) (tab-selected? app-state* tab-id pred)))]
    (try
      (let [pending (with-bindings (assoc (tab-bindings app-state* tab-id)
                                          #'effects/*pending* (doto (effects/init-pending)
                                                                (swap! assoc :run-in-tabs? true)))
                      (try
                        (f)
                        (catch Throwable e
                          (t/error! {:id   :hyper.error/run-in-tabs
                                     :msg  "Error running code in a tab"
                                     :data {:hyper/tab-id tab-id}}
                                    e)))
                      (effects/collect-pending!))]
        (apply-tab-effects! app-state* tab-id pending))
      (catch Throwable e
        (t/error! {:id   :hyper.error/run-in-tabs
                   :msg  "Error applying the effects of code run in a tab"
                   :data {:hyper/tab-id tab-id}}
                  e))))
  nil)

(defn- script-stream-response
  "A response whose event stream runs `js` on the page, then ends."
  [js]
  {:status  200
   :headers {"Content-Type"  "text/event-stream"
             "Cache-Control" "no-cache, no-transform"}
   :body    (effects/format-execute-script-event js)})

(defn sse-events-handler
  "Handler for the SSE event stream.

   Returns a Ring response whose body is a `StreamableResponseBody`; Jetty
   invokes `write-body-to-stream` on a (virtual) thread, where `run-sse-loop!`
   owns the output stream for the connection's lifetime — sending the connected
   event, wiring reactivity, and streaming re-renders.  The SSE headers are set
   on the response map here so they are committed before the body streams.

   A tab that never connected moves to the request's session when the server
   holds that session and the tab is still in its own, leaving its former
   session, which is removed when no tab is left in it.  Any other tab that
   is not of the request's session is refused.  The refusal reloads the page
   when the server does not know the tab, or when the tab was connected
   before; otherwise it is a 404."
  [app-state*]
  (fn [req]
    (let [session-id (:hyper/session-id req)
          tab-id     (:hyper/tab-id req)
          br-quality (when (br/accepts-br? req)
                       (br/quality (:brotli @app-state*)))
          ;; Identity for THIS SSE connection, so a stale half-open connection
          ;; can't detach a tab whose renderer a newer connection took over.
          conn-id    (str (random-uuid))
          headers    (cond-> {"Content-Type"      "text/event-stream"
                              "Cache-Control"     "no-cache, no-transform"
                              "X-Accel-Buffering" "no"}
                       br-quality (assoc "Content-Encoding" "br"))
          ;; Tabs of one browser loaded at once each start their own session,
          ;; and the browser keeps only the last session cookie.
          state      (swap! app-state*
                            (fn [state]
                              (let [tab         (get-in state [:tabs tab-id])
                                    former-id   (:session-id tab)
                                    former-tabs (disj (get-in state [:sessions former-id :tabs]) tab-id)]
                                (if (and tab
                                         (not (:connection-initialized? tab))
                                         (contains? (get-in state [:sessions former-id :tabs]) tab-id)
                                         (not= former-id session-id)
                                         (contains? (:sessions state) session-id))
                                  (-> state
                                      (assoc-in [:tabs tab-id :session-id] session-id)
                                      (update-in [:sessions session-id] #(-> % (dissoc :tabless-at) (update :tabs (fnil conj #{}) tab-id)))
                                      (update :sessions #(if (empty? former-tabs)
                                                           (dissoc % former-id)
                                                           (assoc-in % [former-id :tabs] former-tabs))))
                                  state))))
          tab        (get-in state [:tabs tab-id])]
      (cond
        (and (some? session-id) (= session-id (:session-id tab)))
        {:status  200
         :headers headers
         :body    (reify ring-protocols/StreamableResponseBody
                    (write-body-to-stream [_ _response os]
                      (run-sse-loop! app-state* session-id tab-id os br-quality conn-id)))}

        ;; A tab of another session that never connected, with a request of
        ;; no session the server holds, is what a browser that drops the
        ;; session cookie leaves behind: a reload would loop.
        (or (nil? tab) (:connection-initialized? tab))
        (script-stream-response "window.location.reload()")

        :else
        unknown-tab-response))))

(declare queued-actions-handler)

(defn action-handler
  "Handler for action POST requests: a page posts its tab's action queue as
   `?tab-id=` (see `queued-actions-handler`)."
  [app-state*]
  (fn [req]
    (if-let [tab-id (get-in req [:query-params "tab-id"])]
      (queued-actions-handler app-state* req tab-id)
      {:status  400
       :headers {"Content-Type" "application/json"}
       :body    "{\"error\": \"Missing tab-id\"}"})))

(defn- read-body
  "The request body as a string, or nil when it is empty or unreadable."
  [req]
  (try
    (when-let [body (:body req)]
      (let [s (if (string? body) body (slurp body))]
        (when-not (clojure.string/blank? s) s)))
    (catch Exception _ nil)))

(defn- run-action!
  "Run `action-data`'s fn with the request's `signals` and `client-params`,
   and return its pending effects, after sending its scripts to the tab (see
   `deliver-scripts!`)."
  [app-state* req action-data signals client-params]
  (let [tab-id         (:tab-id action-data)
        req-with-state (assoc req
                              :hyper/app-state app-state*
                              :hyper/router (get @app-state* :router))
        ;; Sync client signal values into server state so the
        ;; render loop can detect changes (e.g. when a user types
        ;; into a data-bind input, the server needs to know the
        ;; latest value for changed-signals diffing).  Recording
        ;; them under :client-signals too keeps the render loop
        ;; from echoing them back as patches.  A path the server
        ;; wrote after the client's last patch keeps the server's
        ;; value, which is then patched to the client.
        signals        (if (and signals tab-id)
                         (-> (swap! app-state* update-in [:tabs tab-id]
                                    (fn [tab]
                                      (-> tab
                                          (update :signals merge (signal/without-unseen-writes tab signals))
                                          (update :client-signals merge signals))))
                             (get-in [:tabs tab-id])
                             (signal/without-unseen-writes signals))
                         signals)]
    (when (and signals tab-id)
      ;; Persist auto-commit optimistics before the action body runs,
      ;; so cursor reads in the action see the committed value.
      (signal/auto-commit! app-state* tab-id signals))
    (when-let [env (:hyper/env req)]
      (when tab-id
        (swap! app-state* assoc-in [:tabs tab-id :env] env)))
    (binding [context/*request*     req-with-state
              context/*signals*     signals
              context/*action-name* (:as action-data)
              effects/*pending*     (effects/init-pending)]
      (t/catch->error! :hyper.error/execute-action
                       ((:fn action-data) client-params))
      (let [pending (effects/collect-pending!)]
        (deliver-scripts! app-state* tab-id (:scripts pending))
        pending))))

(defn- action-lock
  "The lock a tab's queued actions run under, created on first use; nil when
   the tab is gone."
  ^java.util.concurrent.locks.ReentrantLock [app-state* tab-id]
  (-> (swap! app-state* (fn [state]
                          (if (and (contains? (:tabs state) tab-id)
                                   (nil? (get-in state [:tabs tab-id :action-lock])))
                            (assoc-in state [:tabs tab-id :action-lock]
                                      (java.util.concurrent.locks.ReentrantLock.))
                            state)))
      (get-in [:tabs tab-id :action-lock])))

(defn- run-queued-action!
  "Run one action from a tab's queue: action `id` of render `v` of `region`
   (the page when nil), with the signals and client params it was made with.
   Returns its pending effects, or nil when that render is gone."
  [app-state* req tab-id {:keys [id v region signals params]}]
  (if-let [action-data (actions/find-rendered-action app-state* tab-id region v id)]
    (do
      ;; The client made this action on render v of the region, so it has
      ;; applied v and no click can name the region's renders before it.
      (when (and region v)
        (actions/evict-region-renders-before! app-state* tab-id region v))
      (run-action! app-state* req action-data
                   (some-> signals signal/parse-signals)
                   (some-> params (json/parse-string true))))
    (t/log! {:level :warn
             :id    :hyper.error/action-not-found
             :data  {:hyper/action-id id :hyper/render-version v :hyper/region-id region :hyper/tab-id tab-id}
             :msg   "Action not found: the render it was made on is gone"})))

(defn queued-actions-handler
  "Handler for the queue `@hyperAction` posts for tab `tab-id`:
   `{base, actions}`, where `actions` are the tab's actions no successful
   response has covered yet, `{id, seq, v, region, signals, params}` in the order they were
   made, and `base` is the page render version the client shows.  `v` is the
   render version the action was made on and `region` the id of the region
   that render is of, or nil for the page.

   A tab's requests run one at a time.  Actions with a sequence number the tab
   has already run are skipped, so an action sent again, or a request that
   arrives after a later one, runs nothing twice and nothing out of order.
   An action that throws is logged and does not stop the ones after it; the
   response is then a 500, still carrying the cookies of those that ran.
   Afterwards renders before `base` are dropped: no click can name them.
   Then the session is ended or rotated when an action asked for it.
   A tab that is not of the request's session is refused and runs nothing."
  [app-state* req tab-id]
  (let [lock (when (tab-in-session? app-state* req tab-id)
               (action-lock app-state* tab-id))]
    (if (nil? lock)
      unknown-tab-response
      (let [{:keys [base actions]} (json/parse-string (read-body req) true)]
        (.lock lock)
        (try
          ;; Checked again: a request that waited for the lock may find the
          ;; session ended or rotated by the one before it.
          (if-not (tab-in-session? app-state* req tab-id)
            unknown-tab-response
            (let [last-seq (get-in @app-state* [:tabs tab-id :action-seq] 0)
                  results  (->> actions
                                (filter #(< last-seq (:seq %)))
                                (sort-by :seq)
                                (mapv (fn [{:keys [id seq] :as queued}]
                                        (swap! app-state* assoc-in [:tabs tab-id :action-seq] seq)
                                        (try
                                          {:pending (run-queued-action! app-state* req tab-id queued)}
                                          (catch Throwable e
                                            (t/error! {:id   :hyper.error/action-handler
                                                       :msg  "Error executing action handler"
                                                       :data {:hyper/action-id id}}
                                                      e)
                                            {:error e})))))
                  error    (some :error results)
                  sessions (set (keep (comp :session :pending) results))]
              (actions/evict-renders-before! app-state* tab-id base)
              (-> (reduce (fn [response {:keys [pending]}]
                            (cond-> response
                              pending (effects/apply-cookies-to-response pending)))
                          (if error
                            {:status  500
                             :headers {"Content-Type" "application/json"}
                             :body    (json/generate-string {:error (or (.getMessage ^Throwable error) (str error))})}
                            {:status 204})
                          results)
                  (apply-session-effect app-state* req tab-id
                                        (or (sessions :end) (sessions :rotate))))))
          (finally
            (.unlock lock)))))))

(defn- trigger-tab-render!
  "Enqueue a full render for `tab-id` on its currently attached renderer (if
   any).  Used after an upload status transition so a plain-atom `:upload` ref
   — which the app-state watcher does not observe — is still reflected; signal
   and cursor refs already trigger via the watcher, so this is a harmless
   coalesced extra render for them."
  [app-state* tab-id]
  (when-let [trigger! (get-in @app-state* [:tabs tab-id :renderer :trigger-render!])]
    (trigger!)))

(defn upload-handler
  "Handler for multipart file-upload POST requests (`/hyper/upload`).

   Uploads are `h/action`s whose body uses a file param ($form/$files); the
   client posts a real multipart/form-data request here, outside the tab's
   action queue.  Wrapped with Ring's multipart middleware, which streams each
   part to a temp file on disk, this:

   - Looks up the action + its `:upload-ref` by `action-id` in the render it
     was made on: render `v` of `region` (the page when absent) of tab
     `tab-id`, or the tab's latest page render when `v` is absent.
   - Parses the multipart body into the `{:form :files}` client-params and
     folds non-file fields into `context/*signals*` (so `@signal*` reads resolve
     to submitted field values by matching input name).
   - Transitions the status ref :processing -> :done (handler return as
     `:result`) / :error, pushing each change to the client over SSE.
   - Returns 204 (with any cookies from effects), and applies a session
     effect, like the action handler.

   Refuses a tab that is not of the request's session, like the action
   handler."
  [app-state*]
  (fn [req]
    (let [{action-id "action-id" v "v" region "region" tab-id "tab-id"} (:query-params req)
          in-session?                                                   (tab-in-session? app-state* req tab-id)
          action-data                                                   (when (and action-id in-session?)
                                                                          (actions/find-rendered-action
                                                                            app-state* tab-id (not-empty region)
                                                                            (some-> v not-empty parse-long) action-id))]
      (cond
        (not action-id)
        {:status  400
         :headers {"Content-Type" "application/json"}
         :body    "{\"error\": \"Missing action-id\"}"}

        (not in-session?)
        unknown-tab-response
        (not (:fn action-data))
        {:status  404
         :headers {"Content-Type" "application/json"}
         :body    "{\"error\": \"Upload action not found\"}"}

        :else
        (let [{:keys [tab-id upload-ref as]} action-data
              multipart-params               (:multipart-params req)
              client-params                  (uploads/parse-multipart multipart-params)
              signals                        (uploads/form-fields->signals multipart-params)
              req-with-state                 (assoc req
                                                    :hyper/app-state app-state*
                                                    :hyper/router (get @app-state* :router))]
          (when-let [env (:hyper/env req)]
            (when tab-id
              (swap! app-state* assoc-in [:tabs tab-id :env] env)))
          (push-thread-bindings {#'context/*request*     req-with-state
                                 #'context/*signals*     signals
                                 #'context/*action-name* as
                                 #'effects/*pending*     (effects/init-pending)})
          (try
            ;; Body fully received: transfer is complete, processing begins.
            (uploads/set-status! upload-ref {:phase :processing :percent 100 :error nil})
            (trigger-tab-render! app-state* tab-id)
            (let [result (try
                           ((:fn action-data) client-params)
                           (catch Throwable e
                             (uploads/set-status! upload-ref {:phase :error :error (.getMessage e)})
                             (trigger-tab-render! app-state* tab-id)
                             (throw e)))]
              (uploads/set-status! upload-ref {:phase :done :percent 100 :result result :error nil})
              (trigger-tab-render! app-state* tab-id)
              (let [pending (effects/collect-pending!)]
                (deliver-scripts! app-state* tab-id (:scripts pending))
                (-> {:status 204}
                    (effects/apply-cookies-to-response pending)
                    (apply-session-effect app-state* req tab-id (:session pending)))))
            (catch Throwable e
              (t/error! {:id   :hyper.error/upload-handler
                         :msg  "Error executing upload handler"
                         :data {:hyper/action-id action-id}}
                        e)
              {:status  500
               :headers {"Content-Type" "application/json"}
               :body    (json/generate-string {:error (.getMessage e)})})
            (finally
              (pop-thread-bindings))))))))

(defn- extract-route-info
  "Extract route info from a reitit match and Ring request.
   Uses coerced parameters from reitit's coercion middleware when available,
   falling back to raw query params for routes without parameter specs."
  [req]
  (let [match                (:reitit.core/match req)
        route-name           (get-in match [:data :name])
        path                 (:uri req)
        ;; Prefer coerced parameters (set by reitit coercion middleware)
        coerced-path-params  (get-in req [:parameters :path])
        coerced-query-params (get-in req [:parameters :query])
        ;; Fall back to raw params for routes without coercion specs
        raw-path-params      (:path-params match)
        raw-query-params     (into {}
                                   (map (fn [[k v]] [(keyword k) v]))
                                   (:query-params req))]
    {:name         route-name
     :path         path
     :path-params  (or coerced-path-params raw-path-params {})
     :query-params (or coerced-query-params raw-query-params {})}))

(defn- hyper-scripts
  "JavaScript for SPA navigation support, render versions and uploads:
   - hyper.renderOf(el): the render version el was made on and the id of its
     region (null for the page), read from the nearest
     `data-hyper-render-version`.
   - hyper.upload(formData, opts): posts a multipart upload to opts.url with
     the tab id and the render opts.el was made on.
   - hyper.reconnect(delayMs): re-opens the tab's event stream with the `@get`
     the page booted with, immediately when `delayMs === 0`, else after
     `delayMs` (defaulting to a random delay of 1 to 2 seconds).
   - An upload or back/forward navigation answered with a
     `{\"redirect\": url}` body loads url.
   - MutationObserver on #hyper-app watches data-hyper-url attribute changes
     and syncs the browser URL bar via replaceState. Title syncing is handled
     server-side by re-rendering the full <head> (including <title>) via SSE.
   - pageshow listener reloads restored documents so stale tab/action state
     does not survive browser history restoration.
   - popstate listener handles browser back/forward by posting to /hyper/navigate
     and restoring document.title from history state.
   - hyper.startNavigation(url) sets the client-only navigating signal; it is
     cleared when a render changes data-hyper-url, when url is already the
     rendered URL, or when a back/forward request fails.

   Uses c/raw to prevent Chassis from HTML-escaping the JavaScript content
   (e.g., && would become &amp;&amp; which breaks JS syntax)."
  [tab-id base-path]
  [:script
   (c/raw
     (str "
(function() {
  window.hyper = window.hyper || {};
  // Setting data-init, even to its own value, has Datastar run it again.
  // The default random delay spreads out the reconnects of a server's tabs;
  // passing 0 reconnects immediately (used by h/reconnect).
  window.hyper.reconnect = function(delayMs) {
    var reopen = function() {
      document.body.setAttribute('data-init', document.body.getAttribute('data-init'));
    };
    if (delayMs === 0) {
      reopen();
    } else {
      setTimeout(reopen, delayMs == null ? 1000 + Math.random() * 1000 : delayMs);
    }
  };
  // A response body of {redirect: url} sends the tab to url with a full page
  // load.  Returns whether it did.
  var followRedirect = function(text) {
    var body = null;
    try { body = JSON.parse(text); } catch (e) {}
    if (body && typeof body.redirect === 'string') {
      window.location.assign(body.redirect);
      return true;
    }
    return false;
  };
  // The render el was made on: the version on the nearest element carrying
  // one (a region's root after its partial render, else #hyper-app) and the
  // id of that region, null for #hyper-app.
  window.hyper.renderOf = function(el) {
    var app = document.getElementById('hyper-app');
    var root = (el && el.closest && el.closest('[data-hyper-render-version]')) || app;
    var v = root ? root.getAttribute('data-hyper-render-version') : null;
    return { v: v == null ? null : parseInt(v, 10),
             region: root && root !== app ? root.id : null };
  };
  // Multipart upload via XMLHttpRequest so we get real upload progress
  // (fetch does not expose request-body progress). fd is a FormData; opts has
  // {url, el, start?, progress?(0-100), error?}. The signal callbacks are supplied
  // by hyper.uploads/build-upload-expr so progress/phase land in a Datastar
  // signal without a server round-trip; the server pushes processing/done over
  // SSE. Same-origin, so the session cookie rides along automatically.
  window.hyper.upload = function(fd, opts) {
    opts = opts || {};
    var render = window.hyper.renderOf(opts.el);
    var url = opts.url + '&tab-id=" tab-id "'
      + (render.v == null ? '' : '&v=' + render.v)
      + (render.region == null ? '' : '&region=' + encodeURIComponent(render.region));
    try { if (opts.start) opts.start(); } catch (e) {}
    var xhr = new XMLHttpRequest();
    xhr.open('POST', url, true);
    if (xhr.upload && opts.progress) {
      xhr.upload.onprogress = function(e) {
        if (e.lengthComputable) {
          opts.progress(Math.round((e.loaded / e.total) * 100));
        }
      };
    }
    xhr.onreadystatechange = function() {
      if (xhr.readyState === 4) {
        var isJson = (xhr.getResponseHeader('Content-Type') || '').indexOf('application/json') === 0;
        if (xhr.status === 200 && isJson && followRedirect(xhr.responseText)) return;
        if (xhr.status >= 400) { if (opts.error) opts.error(xhr.status); }
        else if (opts.progress) { opts.progress(100); }
      }
    };
    xhr.onerror = function() { if (opts.error) opts.error(0); };
    xhr.send(fd);
    return undefined;
  };
  var setNavigating = function(v) {
    document.body.dispatchEvent(new CustomEvent('" signal/navigating-event "', {detail: v}));
  };
  // Marks a navigation to url as pending.  When url is already the rendered
  // URL (a same-route click, or A -> B -> A before B rendered) it clears the
  // flag instead: the render that lands will not change data-hyper-url, so
  // nothing else would clear it.
  window.hyper.startNavigation = function(url) {
    var el = document.getElementById('hyper-app');
    setNavigating(!el || url !== el.getAttribute('data-hyper-url'));
  };
  window.hyper.endNavigation = function() {
    setNavigating(false);
  };
  var appEl = document.getElementById('hyper-app');
  if (appEl) {
    // Seed the initial history entry with the current title so back-navigation restores it
    window.history.replaceState({title: document.title}, '', window.location.href);
    var observer = new MutationObserver(function(mutations) {
      for (var i = 0; i < mutations.length; i++) {
        if (mutations[i].attributeName === 'data-hyper-squint-version') {
          var version = appEl.getAttribute('data-hyper-squint-version');
          if (window.hyper_squint_version && version && version !== window.hyper_squint_version) {
            window.location.reload();
          }
        }
        if (mutations[i].attributeName === 'data-hyper-url') {
          setNavigating(false);
          var url = appEl.getAttribute('data-hyper-url');
          if (url && url !== window.location.pathname + window.location.search) {
            window.history.replaceState({title: document.title}, '', url);
          }
        }
      }
    });
    observer.observe(appEl, { attributes: true, attributeFilter: ['data-hyper-url', 'data-hyper-squint-version'] });
  }
  window.addEventListener('pageshow', function(event) {
    var nav = performance.getEntriesByType && performance.getEntriesByType('navigation')[0];
    if (event.persisted || (nav && nav.type === 'back_forward')) {
      window.location.reload();
    }
  });
  window.addEventListener('popstate', function(e) {
    if (e.state && e.state.title) {
      document.title = e.state.title;
    }
    var path = window.location.pathname + window.location.search;
    window.hyper.startNavigation(path);
    fetch('" base-path "/hyper/navigate?tab-id=" tab-id "&path=' + encodeURIComponent(path), {
      method: 'POST',
      headers: {'Content-Type': 'application/json'}
    }).then(function(r) {
      if (!r.ok) { setNavigating(false); return; }
      return r.text().then(followRedirect);
    }, function() { setNavigating(false); });
  });
})();
"))])

(defn action-script
  "A module script that adds the `@hyperAction(id, clientParams)` Datastar
   action, imported from `datastar-url`, the module URL the page loads
   Datastar from, so it registers with the page's Datastar.

   Each call numbers the action and queues it with the page's signals as they
   are now, the client params, and the render version of the HTML it was made
   on (`data-hyper-render-version` on the nearest region or #hyper-app) with
   the id of that region (nil for #hyper-app).  Every
   request posts all actions that no successful response has covered yet, so
   the server, which skips sequence numbers it has already run, runs each
   action once and in the order they were made, whichever request arrives
   first.  Numbering continues from `action-seq`, the last sequence number the
   server ran for the tab.

   A request that does not reach the server is retried as Datastar's own
   requests are: up to ten times, waiting a second and then twice as long each
   time, up to thirty.  A request that gets an error response, or runs out of
   retries, is logged to the console and its actions go with the next request.
   A response with a `{\"redirect\": url}` body loads url, and drops the
   queue.

   Each request dispatches Datastar's `datastar-fetch` events for the action's
   element (`started`, `error` for an error response, `retrying`,
   `retries-failed`, `finished`), as Datastar's own requests do, so
   `data-indicator` works with actions."
  [datastar-url tab-id base-path action-seq]
  [:script {:type "module"}
   (c/raw
     (str "
import { action, filtered } from '" (utils/escape-js-string datastar-url) "';
const url = '" base-path "/hyper/actions?tab-id=" tab-id "';
let lastSeq = " (long (or action-seq 0)) ";
let queue = [];
// The event Datastar's own requests dispatch, which data-indicator listens for.
const fetchEvent = (type, el, argsRaw = {}) =>
  document.dispatchEvent(new CustomEvent('datastar-fetch', { detail: { type, el, argsRaw } }));
// Datastar's defaults for retrying a request that did not reach the server.
const retryInterval = 1000, retryScaler = 2, retryMaxWait = 30000, retryMaxCount = 10;
// A wait between retries ends early when a response arrives, since that
// response may have covered the waiting action too.
const wakes = new Set();
const wait = (ms) => new Promise((resolve) => {
  const wake = () => { clearTimeout(timer); wakes.delete(wake); resolve(); };
  const timer = setTimeout(wake, ms);
  wakes.add(wake);
});
// Posts the queue until a response arrives for the action numbered seq, or
// another request has covered it.
const post = async (el, seq) => {
  let interval = retryInterval;
  for (let retries = 0; queue.some((a) => a.seq === seq); retries++) {
    let r;
    try {
      r = await fetch(url, {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ base: window.hyper.renderOf(null).v, actions: queue })
      });
    } catch (e) {
      if (retries >= retryMaxCount) {
        console.error('hyper: action request failed', e);
        fetchEvent('retries-failed', el);
        if (window.hyper && window.hyper.endNavigation) window.hyper.endNavigation();
        return;
      }
      fetchEvent('retrying', el);
      await wait(interval);
      interval = Math.min(interval * retryScaler, retryMaxWait);
      continue;
    }
    if (r.ok) {
      queue = queue.filter((a) => a.seq > seq);
      const redirect = (r.headers.get('Content-Type') || '').startsWith('application/json')
        ? await r.json().then((body) => body && body.redirect, () => null)
        : null;
      // The page is leaving: nothing still queued is sent again.
      if (typeof redirect === 'string') {
        queue = [];
        window.location.assign(redirect);
      }
    } else {
      console.error('hyper: action request failed with status ' + r.status);
      fetchEvent('error', el, { status: String(r.status) });
      if (window.hyper && window.hyper.endNavigation) window.hyper.endNavigation();
    }
    [...wakes].forEach((wake) => wake());
    return;
  }
};
action({
  name: 'hyperAction',
  apply({ el, error }, id, params) {
    if (!id) throw error('HyperActionNoIdProvided');
    const seq = ++lastSeq;
    const { v, region } = window.hyper.renderOf(el);
    queue.push({ id, seq, v, region,
                 signals: JSON.stringify(filtered({ include: /.*/, exclude: /(^|\\.)_/ })),
                 params: params === undefined ? null : JSON.stringify(params) });
    fetchEvent('started', el);
    return post(el, seq).finally(() => fetchEvent('finished', el));
  }
});
"))])

(def default-sse-retry
  "The retry options of the SSE connection, in `:sse-retry` of
   `create-handler`: retried also when the server ends the stream
   (`:retry :always`), as when it restarts, with Datastar's exponential
   backoff (1s initial interval, 2x scaler, 30s max wait), and for as long as
   the server stays down (`:retry-max-count ##Inf`)."
  {:retry           :always
   :retry-max-count ##Inf})

(def ^:private sse-retry-keys
  [[:retry "retry"]
   [:retry-interval "retryInterval"]
   [:retry-scaler "retryScaler"]
   [:retry-max-wait "retryMaxWait"]
   [:retry-max-count "retryMaxCount"]])

(def ^:private sse-retry-key-set
  (set (map first sse-retry-keys)))

(def ^:private valid-sse-retry-modes
  #{:auto :error :always :never})

(defn- finite-number? [v]
  (and (number? v)
       (not (Double/isNaN (double v)))
       (not (Double/isInfinite (double v)))))

(defn validate-sse-retry!
  "Validate `:sse-retry` options for `create-handler` / `sse-connect-expr`.
   Throws `ex-info` on invalid type, unknown keys, or out-of-range values."
  [sse-retry]
  (when (some? sse-retry)
    (when-not (map? sse-retry)
      (throw (ex-info ":sse-retry must be a map, such as {:retry-interval 2000}."
                      {:sse-retry sse-retry})))
    (when-let [unknown (seq (remove sse-retry-key-set (keys sse-retry)))]
      (throw (ex-info (str "Unknown :sse-retry key(s): " (pr-str (vec unknown))
                           ". Allowed keys: " (pr-str (mapv first sse-retry-keys)))
                      {:sse-retry sse-retry :unknown (vec unknown)})))
    (when-let [mode (:retry sse-retry)]
      (when-not (contains? valid-sse-retry-modes mode)
        (throw (ex-info (str ":sse-retry :retry must be one of " (pr-str valid-sse-retry-modes)
                             " (or nil), got " (pr-str mode))
                        {:sse-retry sse-retry :retry mode}))))
    (doseq [k     [:retry-interval :retry-max-wait]
            :let  [v (get sse-retry k)]
            :when (some? v)]
      (when-not (and (finite-number? v) (not (neg? v)))
        (throw (ex-info (str ":sse-retry " k " must be a non-negative finite number (or nil), got " (pr-str v))
                        {:sse-retry sse-retry k v}))))
    (when-let [v (:retry-scaler sse-retry)]
      (when-not (and (finite-number? v) (pos? v))
        (throw (ex-info (str ":sse-retry :retry-scaler must be a positive finite number (or nil), got " (pr-str v))
                        {:sse-retry sse-retry :retry-scaler v}))))
    (when-let [v (:retry-max-count sse-retry)]
      (when-not (and (number? v) (not (Double/isNaN (double v))) (not (neg? v)))
        (throw (ex-info (str ":sse-retry :retry-max-count must be a non-negative number or ##Inf (or nil), got " (pr-str v))
                        {:sse-retry sse-retry :retry-max-count v}))))))

(defn- js-fetch-option-value [v]
  (cond (keyword? v) (str "'" (name v) "'")
        (string? v)  (signal/clj->js-literal v)
        (= ##Inf v)  "Infinity"
        :else        (str v)))

(defn sse-connect-expr
  "The Datastar `@get` expression that opens (or re-opens) this tab's SSE
   connection.  Used by the initial `<body>` `data-init` (and re-run by
   `window.hyper.reconnect` / `h/reconnect`), so endpoint, base-path, and
   fetch options can never drift.

   `sse-retry` is merged over `default-sse-retry`; a key set to nil falls
   back to Datastar's default."
  [{:keys [base-path tab-id open-when-hidden? sse-retry]}]
  (validate-sse-retry! sse-retry)
  (let [retry    (merge default-sse-retry sse-retry)
        opt-strs (concat (when open-when-hidden? ["openWhenHidden: true"])
                         (for [[k js-k] sse-retry-keys
                               :let     [v (get retry k)]
                               :when    (some? v)]
                           (str js-k ": " (js-fetch-option-value v))))]
    (str "@get('" base-path "/hyper/events?tab-id=" tab-id "'"
         (when (seq opt-strs)
           (str ", {" (clojure.string/join ", " opt-strs) "}"))
         ")")))

(defn- page-response
  "Assemble a full HTML document Ring response from a render-tab result.

   Shared by page-handler and not-found-handler so both emit identical document
   scaffolding, differing only in `status` and `fallback-title` (the <title>
   used when the result has no :title)."
  [result {:keys [datastar-url open-when-hidden? sse-retry base-path webkit-sse-shim? core-version tree-shake? squint-core-url signal-seq action-seq]
           :or   {open-when-hidden? true
                  base-path         ""
                  webkit-sse-shim?  true}}
   req tab-id status fallback-title]
  (let [{:keys [title head-html body-html declared-signals]} result
        title                                                (or title fallback-title)
        sig-attrs                                            (signal/format-signal-attrs declared-signals)
        div-attrs                                            (cond-> {:id "hyper-app"}
                                                               tree-shake? (assoc :data-hyper-squint-version core-version)
                                                               (:url result) (assoc :data-hyper-url (:url result))
                                                               (:render-version result) (assoc :data-hyper-render-version (:render-version result))
                                                               sig-attrs (merge sig-attrs)
                                                               signal-seq (assoc (keyword (str "data-signals:" (name signal/seq-key))) signal-seq))
        ;; WebKit/Safari fetch-streaming strand workaround: inject the
        ;; EventSource shim only for affected user agents, before the datastar
        ;; script so window.fetch is patched before datastar opens the stream.
        webkit-shim                                          (when (and webkit-sse-shim?
                                                                        webkit-sse-shim-js
                                                                        (safari-request? req))
                                                               [:script (c/raw webkit-sse-shim-js)])
        html                                                 (c/html
                                                               [c/doctype-html5
                                                                [:html
                                                                 [:head
                                                                  [:meta {:charset "UTF-8"}]
                                                                  [:meta {:name "viewport" :content "width=device-width, initial-scale=1"}]
                                                                  [:title title]
                                                                  webkit-shim
                                                                  [:script {:type "module"}
                                                                   (c/raw (str "import * as sc from '" (or squint-core-url (str base-path "/hyper/squint-core.js?v=" core-version)) "';\n"
                                                                               "window.hyper_sc = sc;"
                                                                               (when tree-shake? (str "\nwindow.hyper_squint_version = '" core-version "';"))))]
                                                                  [:script {:type "module" :src datastar-url}]
                                                                  (action-script datastar-url tab-id base-path action-seq)
                                                                  (when head-html (c/raw head-html))]
                                                                 [:body
                                                                  (merge
                                                                    ;; Declare + maintain the client-only connection signals
                                                                    ;; ($_hyperConnected / $_hyperConnection) from Datastar's
                                                                    ;; fetch lifecycle.  Lives on <body> so it persists across
                                                                    ;; SSE re-renders (only #hyper-app and <head> are morphed).
                                                                    (signal/connection-attrs)
                                                                    (signal/navigation-attrs)
                                                                    ;; Last: Datastar applies attributes in order, and the
                                                                    ;; @get fires its `started` fetch event immediately, so the
                                                                    ;; listener above must already be attached to see it.
                                                                    {:data-init (sse-connect-expr {:base-path         base-path
                                                                                                   :tab-id            tab-id
                                                                                                   :open-when-hidden? open-when-hidden?
                                                                                                   :sse-retry         sse-retry})})
                                                                  [:div div-attrs (c/raw body-html)]
                                                                  (hyper-scripts tab-id base-path)]]])]
    {:status  status
     :headers {"Content-Type" "text/html; charset=utf-8"}
     :body    html}))

(defn- page-opts
  "`opts` for `page-response` of a render of tab `tab-id`, with the signal
   patch number its signals stand at and the last action sequence number the
   tab ran."
  [app-state* tab-id opts]
  (assoc opts
         :core-version (squint-core-version app-state*)
         :tree-shake? (:tree-shake? @app-state*)
         :action-seq (get-in @app-state* [:tabs tab-id :action-seq] 0)
         :signal-seq (-> (swap! app-state* update-in [:tabs tab-id] signal/advance-seq)
                         (get-in [:tabs tab-id :signal-seq] 0))))

(defn- link-page-tab!
  "Link the tab a page load for `req` renders into to the request's session,
   and return `[req new-tab?]`: `req` with that tab's id, and whether the tab
   was created for this request.  The tab is the request's tab, or a new one
   when the request's tab belongs to another session.  A tab without a stream
   attached counts as disconnected from now until its stream connects."
  [app-state* req]
  (let [session-id (:hyper/session-id req)
        owner      (get-in @app-state* [:tabs (:hyper/tab-id req) :session-id])
        tab-id     (if (and owner (not= owner session-id))
                     (state/generate-tab-id)
                     (:hyper/tab-id req))
        new-tab?   (not (contains? (:tabs @app-state*) tab-id))]
    (state/get-or-create-tab! app-state* session-id tab-id)
    (swap! app-state* update :tabs
           (fn [tabs]
             (cond-> tabs
               (and (contains? tabs tab-id)
                    (nil? (get-in tabs [tab-id :renderer])))
               (assoc-in [tab-id :disconnected-at] (System/currentTimeMillis)))))
    [(assoc req :hyper/tab-id tab-id) new-tab?]))

(defn- remove-page-tab!
  "Tear down tab `tab-id`, made for page request `req` whose render returned
   a Ring response.  A session the render rotated is kept for the page the
   response leads to, stamped `:tabless-at` when the tab was its last (see
   `reap-disconnected-tabs!`)."
  [app-state* req tab-id]
  (let [request-id (:hyper/session-id req)
        now        (System/currentTimeMillis)]
    (swap! app-state*
           (fn [state]
             (let [session-id (get-in state [:tabs tab-id :session-id])]
               (if (and (not= request-id session-id)
                        (contains? (:sessions state) session-id))
                 (-> state
                     (assoc-in [:tabs tab-id :session-id] request-id)
                     (update-in [:sessions session-id]
                                (fn [session]
                                  (let [session (update session :tabs disj tab-id)]
                                    (cond-> session
                                      (empty? (:tabs session)) (assoc :tabless-at now))))))
                 state))))
    (cleanup-tab! app-state* tab-id)))

(defn page-handler
  "Wrap a page render function to provide full HTML response.
   Delegates rendering to render/render-tab so initial page loads share
   the same render pipeline as SSE updates (error boundaries, live route
   re-resolution, title/head resolution).

   A render that returns a Ring response is returned as is, and leaves no
   tab behind unless the tab existed before the request.  A page sets the
   session cookie, renewing its expiry.

   Options:
   - :datastar-url - URL the page loads the Datastar module from."
  [app-state* opts]
  (fn [render-fn]
    (fn [req]
      (let [[req new-tab?] (link-page-tab! app-state* req)
            tab-id         (:hyper/tab-id req)
            session-id     (:hyper/session-id req)
            route-info     (extract-route-info req)]

        (render/register-render-fn! app-state* tab-id render-fn)
        (state/set-tab-route! app-state* tab-id route-info)
        (when-let [env (:hyper/env req)]
          (swap! app-state* assoc-in [:tabs tab-id :env] env))

        (let [result (render/render-tab app-state* session-id tab-id req)]
          ;; Ring response passthrough (e.g. a 302 redirect)
          (if (:status result)
            (do (when new-tab? (remove-page-tab! app-state* req tab-id))
                result)
            (-> (page-response result (page-opts app-state* tab-id opts) req tab-id 200 "Hyper App")
                (with-session-cookie app-state* req))))))))

(defn- not-found-handler
  "Reitit default-handler for unmatched routes: renders the configured
   :not-found view as a full Hyper page with HTTP 404.

   Registers the not-found render-fn and a nameless route from the request URI;
   render-tab falls back to the stored render-fn when the route has no :name,
   so no reitit route is needed and the SSE connection re-renders the view.
   A render that returns a Ring response leaves no tab behind, like in
   `page-handler`."
  [app-state* opts]
  (fn [req]
    (let [[req new-tab?] (link-page-tab! app-state* req)
          tab-id         (:hyper/tab-id req)
          session-id     (:hyper/session-id req)
          not-found-fn   (get @app-state* :not-found)
          route-info     {:path         (:uri req)
                          :query-params (into {}
                                              (map (fn [[k v]] [(keyword k) v]))
                                              (:query-params req))}]
      (render/register-render-fn! app-state* tab-id not-found-fn)
      (state/set-tab-route! app-state* tab-id route-info)
      (when-let [env (:hyper/env req)]
        (swap! app-state* assoc-in [:tabs tab-id :env] env))
      (let [result (render/render-tab app-state* session-id tab-id req)]
        ;; Ring response passthrough (e.g. a redirect from render middleware)
        (if (:status result)
          (do (when new-tab? (remove-page-tab! app-state* req tab-id))
              result)
          (-> (page-response result (page-opts app-state* tab-id opts) req tab-id 404 "Not Found")
              (with-session-cookie app-state* req)))))))

(defn- components-js-handler
  "Serve the assembled client-components ES module bundle.

   The bundle URL carries the current content hash in its query string
   (`?v=<hash>`, see hyper.component.bundle/head-script-tag), so a registry
   change rotates the URL rather than invalidating a cached response.

   This endpoint always serves the *current* bundle, so it only promises
   `immutable` caching when the requested `?v=` matches the hash actually
   being served.  Honouring `immutable` for a stale `?v=` would poison the
   browser cache — it would store the new content under the old, immutable
   URL forever, so a later URL reuse (e.g. reverting an edit) would serve
   that stale entry until a hard refresh.  A mismatched (or missing) `?v=`
   is therefore served `no-cache` so the browser always revalidates."
  [app-state*]
  (fn [req]
    (if-let [{:keys [js hash]} (component.bundle/bundle (:source-map? @app-state*))]
      (let [requested (get-in req [:query-params "v"])
            matched?  (= requested hash)]
        {:status  200
         :headers {"Content-Type"  "text/javascript; charset=utf-8"
                   "Cache-Control" (if matched?
                                     "public, max-age=31536000, immutable"
                                     "no-cache")
                   "ETag"          (str "\"" hash "\"")}
         :body    js})
      {:status  404
       :headers {"Content-Type" "text/plain"}
       :body    "No components registered"})))

(defn- components-js-map-handler
  "Serve the source map of the client-components bundle if :source-map? is true."
  [app-state*]
  (fn [_req]
    (if-let [source-map (when (:source-map? @app-state*)
                          (:source-map (component.bundle/bundle true)))]
      {:status  200
       :headers {"Content-Type"  "application/json; charset=utf-8"
                 "Cache-Control" "no-cache"}
       :body    source-map}
      {:status  404
       :headers {"Content-Type" "text/plain"}
       :body    "No source map"})))

(defn- squint-core-js-handler
  "Returns a handler that serves squint's core.js from the classpath.
   Serves only the functions h/expr output uses if tree-shake? is true, which needs babashka.esbuild.
   Caches the response as immutable if its v query parameter is the current version."
  [app-state* tree-shake?]
  (let [js      (slurp (io/resource "squint/core.js"))
        js-br   (delay (br/compress js :quality 11))
        core-js (when tree-shake? (requiring-resolve 'hyper.expr.bundle/core-js))]
    (fn [req]
      (let [br?  (br/accepts-br? req)
            body (cond
                   core-js (let [{:keys [js br]} (core-js (used-core-vars))]
                             (if br? br js))
                   br?     @js-br
                   :else   js)]
        {:status  200
         :headers (cond-> {"Content-Type"  "text/javascript; charset=utf-8"
                           "Cache-Control" (if (= (get-in req [:query-params "v"])
                                                  (squint-core-version app-state*))
                                             "public, max-age=31536000, immutable"
                                             "no-cache")}
                    br? (assoc "Content-Encoding" "br"))
         :body    body}))))

(defn- -navigation-parameters
  "Coerces navigation parameters with the matched GET route's param coercers."
  [match request]
  (when-let [coercers (get-in match [:result :get :data ::routes/params :coercers])]
    (coercion/coerce-request coercers (assoc request :path-params (:path-params match)))))

(defn- navigate-handler
  "Handler for popstate/navigation POST requests.
   Looks up the route for the given path and updates the tab's route + render fn.
   Refuses a tab that is not of the request's session."
  [app-state*]
  (fn [req]
    (let [path        (get-in req [:query-params "path"])
          tab-id      (:hyper/tab-id req)
          router      (get @app-state* :router)
          route-index (routes/live-route-index app-state*)]
      (cond
        (not (and path tab-id router))
        {:status  400
         :headers {"Content-Type" "application/json"}
         :body    "{\"error\": \"Missing path or tab-id\"}"}

        (not (tab-in-session? app-state* req tab-id))
        unknown-tab-response

        :else
        (let [[path-part query-string] (clojure.string/split path #"\?" 2)
              raw-query-params         (state/parse-query-string query-string)
              ;; Match the path using the reitit router
              match                    (reitit/match-by-path router path-part)]
          (when-let [env (:hyper/env req)]
            (swap! app-state* assoc-in [:tabs tab-id :env] env))
          (if-not match
            ;; No route matched — when :not-found is set, register it and set
            ;; the route so the route watcher re-renders the 404 over SSE and
            ;; syncs the URL bar, matching an initial-load 404.  When disabled
            ;; (nil), reply with the plain JSON 404.
            (if-let [not-found-fn (get @app-state* :not-found)]
              (do
                (render/register-render-fn! app-state* tab-id not-found-fn)
                (state/set-tab-route! app-state* tab-id
                                      {:path         path-part
                                       :query-params raw-query-params})
                {:status  200
                 :headers {"Content-Type" "application/json"}
                 :body    "{\"success\": true}"})
              {:status  404
               :headers {"Content-Type" "application/json"}
               :body    "{\"error\": \"Route not found\"}"})

            (let [route-name   (get-in match [:data :name])
                  ;; Coerce parameters using reitit's coercion if the route has specs
                  coerced      (-navigation-parameters match (assoc req :query-params raw-query-params))
                  query-params (or (:query coerced) raw-query-params {})
                  path-params  (or (:path coerced) (:path-params match) {})
                  render-fn    (routes/find-render-fn route-index route-name)]
              (when render-fn
                (render/register-render-fn! app-state* tab-id render-fn))
              ;; Setting the route triggers the route watcher,
              ;; which handles re-rendering and URL updates via SSE
              (state/set-tab-route! app-state* tab-id
                                    {:name         route-name
                                     :path         path-part
                                     :path-params  path-params
                                     :query-params query-params})
              {:status  200
               :headers {"Content-Type" "application/json"}
               :body    "{\"success\": true}"})))))))

(defn- -coercion-response
  "Encodes a coercion error response as JSON with its HTTP content type."
  [response]
  (-> response
      (assoc-in [:headers "Content-Type"] "application/json; charset=utf-8")
      (update :body json/generate-string)))

(defn- -wrap-coercion-errors
  "Returns sendable validation responses and propagates unrelated failures."
  [handler]
  (fn
    ([request]
     (try
       (handler request)
       (catch Exception error
         (ring-coercion/handle-coercion-exception error -coercion-response #(throw %)))))
    ([request respond raise]
     (let [fail (fn [error]
                  (ring-coercion/handle-coercion-exception
                    error (comp respond -coercion-response) raise))]
       (try
         (handler request respond fail)
         (catch Exception error (fail error)))))))

(defn- build-ring-handler
  "Build the Ring handler for the given user routes.
   Wraps user :get handlers with page-handler, combines with hyper system routes,
   compiles the reitit router, and updates app-state with the current routes and router.
   The supplied default-handler renders the :not-found view when no route matches.
   Returns the compiled Ring handler (without outer middleware)."
  [user-routes app-state* page-wrapper system-routes default-handler]
  (let [flat-routes    (-> user-routes routes/annotate-render-middleware reitit/router reitit/routes)
        wrapped-routes (mapv (fn [[path route-data]]
                               (if (and (:get route-data) (not (:hyper/disabled? route-data)))
                                 [path (update route-data :get (fn [handler] (page-wrapper handler)))]
                                 [path route-data]))
                             flat-routes)
        router         (routes/build-router (concat system-routes wrapped-routes)
                                            {:param-transformer (:param-transformer @app-state*)
                                             :route-index       (into {}
                                                                      (keep (fn [[_path data]]
                                                                              (when-let [n (:name data)]
                                                                                [n data])))
                                                                      flat-routes)
                                             :middleware        [-wrap-coercion-errors
                                                                 ring-coercion/coerce-request-middleware]})
        ring-handler   (ring/ring-handler router default-handler)]
    ;; Store the flattened routes, router, and Ring handler in app-state so
    ;; actions/renders/navigation and tab watchers see updates atomically.
    (swap! app-state* assoc
           :router router
           :routes flat-routes
           :ring-handler ring-handler)
    ring-handler))

(defn- wrap-static
  "Optionally serve static assets.

   This is intentionally lightweight: it makes it easy for Hyper consumers to
   serve precompiled assets (e.g. Tailwind CSS output) without Hyper needing to
   know about the asset pipeline.

   Options:
   - :static-resources  Classpath resource root(s) (e.g. \"public\"), served by URI
   - :static-dir        Filesystem directory (or directories) to serve (useful in dev)

   When enabled, adds content-type + not-modified support."
  [handler {:keys [static-resources static-dir]}]
  (let [resource-roots (cond
                         (nil? static-resources) nil
                         (sequential? static-resources) static-resources
                         :else [static-resources])
        static-dirs    (cond
                         (nil? static-dir) nil
                         (sequential? static-dir) static-dir
                         :else [static-dir])
        handler'       (cond-> handler
                         (seq resource-roots) (as-> h
                                                    (reduce (fn [acc root]
                                                              (resource/wrap-resource acc root))
                                                            h
                                                            resource-roots))
                         (seq static-dirs) (as-> h
                                                 (reduce (fn [acc dir]
                                                           (file/wrap-file acc dir))
                                                         h
                                                         static-dirs)))]
    (if (or (seq resource-roots) (seq static-dirs))
      (-> handler'
          (content-type/wrap-content-type)
          (not-modified/wrap-not-modified))
      handler)))

(defn- resolve-datastar-url
  "The Datastar module URL for handler `opts`: their `:datastar-url`, or the
   default when they have none.  Throws when it is not a non-blank string, or
   when `opts` carry `:datastar-script`, the option it replaced."
  [opts]
  (when (contains? opts :datastar-script)
    (throw (ex-info (str ":datastar-script is no longer supported. Pass the URL of the Datastar module "
                         "as :datastar-url; Hyper adds the script tag itself.")
                    {:datastar-script (:datastar-script opts)})))
  (let [url (get opts :datastar-url default-datastar-url)]
    (when-not (and (string? url) (not (clojure.string/blank? url)))
      (throw (ex-info (str ":datastar-url must be the URL of the Datastar module. Hyper loads Datastar "
                           "from it and imports it to register @hyperAction.")
                      {:datastar-url url})))
    url))

(defn endpoint
  "The hyper endpoint `uri` names under `base-path`: `:action`, `:upload`,
   `:navigate`, `:events` or `:cookies`, or nil for any other URI."
  [base-path uri]
  (get {(str base-path "/hyper/actions")  :action
        (str base-path "/hyper/upload")   :upload
        (str base-path "/hyper/navigate") :navigate
        (str base-path "/hyper/events")   :events
        (str base-path "/hyper/cookies")  :cookies}
       uri))

(defn- wrap-middleware-redirects
  "`handler` wrapped in the app's Ring `middleware`.  A 3xx with a Location
   that the middleware returns for an action, upload, navigation or event
   stream request becomes a response that sends the tab there with a full
   page load: a JSON `{\"redirect\": location}` body, or for the event stream
   a stream that runs the page load.  The redirect's other headers and its
   `:cookies` are kept.  A request to collect cookies kept for a tab (see
   `cookies-handler`) skips the middleware: its token is its authorization,
   and its cookie may name a session the server no longer holds."
  [handler middleware base-path]
  (let [own-handler (fn [req]
                      (let [resp (handler req)]
                        (cond-> resp
                          (map? resp) (vary-meta assoc ::handler-response true))))
        app-handler (reduce (fn [h mw] (mw h)) own-handler (reverse (vec middleware)))]
    (fn [req]
      (let [kind     (endpoint base-path (:uri req))
            resp     (if (= :cookies kind)
                       (handler req)
                       (app-handler req))
            status   (:status resp)
            location (when (map? resp) (ring-response/get-header resp "Location"))]
        (if (and location
                 (int? status)
                 (<= 300 status 399)
                 (not (::handler-response (meta resp)))
                 (#{:action :upload :navigate :events} kind))
          (let [kept (into {}
                           (remove (fn [[k _]]
                                     (#{"location" "content-type" "content-length"}
                                      (clojure.string/lower-case k))))
                           (:headers resp))]
            (cond-> (update (if (= :events kind)
                              (script-stream-response
                                (str "window.location.assign('" (utils/escape-js-string location) "')"))
                              {:status  200
                               :headers {"Content-Type" "application/json"}
                               :body    (json/generate-string {:redirect location})})
                            :headers #(merge kept %))
              (:cookies resp) (assoc :cookies (:cookies resp))))
          resp)))))

(defn- wrap-refuse-cross-site
  "`handler`, refusing with a 403 a request to one of hyper's endpoints under
   `base-path` whose `Sec-Fetch-Site` header is `same-site` or `cross-site`."
  [handler base-path]
  (fn [req]
    (if (and (endpoint base-path (:uri req))
             (#{"same-site" "cross-site"}
              (some-> (get-in req [:headers "sec-fetch-site"])
                      clojure.string/trim
                      clojure.string/lower-case)))
      {:status  403
       :headers {"Content-Type" "application/json"}
       :body    "{\"error\": \"Cross-site request\"}"}
      (handler req))))

(defn create-handler
  "Create a Ring handler for the hyper application.

   routes: Vector of reitit routes, or a Var holding routes for live reloading.
           When a Var is provided, route changes are picked up on the next request
           without restarting the server — ideal for REPL-driven development.
   app-state*: Atom containing application state

   Options:
   - :head              Hiccup nodes appended to the <head> (e.g. stylesheet <link>),
                        or (fn [req] ...) -> hiccup nodes appended to the <head>
   - :datastar-url      URL the page loads the Datastar module from (default:
                        `default-datastar-url`).  It must serve Datastar's ES
                        module bundle: Hyper imports `action` and `filtered`
                        from it.
   - :open-when-hidden? Keep the SSE connection open when the browser tab is hidden
                        (default true). When false, Datastar closes the connection
                        on tab hide and reopens it when the tab becomes visible.
   - :sse-retry         Map of Datastar's retry options for the SSE connection,
                        merged over `default-sse-retry` (`{:retry :always
                        :retry-max-count ##Inf}`, using Datastar's exponential
                        backoff defaults of 1s interval, 2x scaler, 30s max
                        wait): `:retry` (`:auto`, `:error`, `:always` or
                        `:never`), `:retry-interval`, `:retry-scaler`,
                        `:retry-max-wait` and `:retry-max-count`.  A key set
                        to nil uses Datastar's default.
   - :webkit-sse-shim?  Inject a small client shim (into <head>, only for
                        WebKit/Safari user agents) that routes the GET render
                        stream through a native EventSource instead of
                        fetch+ReadableStream, working around a WebKit bug where a
                        large isolated SSE patch is held back until the next
                        write.  Other browsers are unaffected and never receive
                        it.  Default true; pass false to disable.
   - :base-path         URL path prefix for reverse-proxy deployments where the app
                        is served under a subfolder (e.g. \"/my-app\"). When set,
                        all internal hyper endpoints (/hyper/events, /hyper/actions,
                        /hyper/navigate) are mounted and referenced under this prefix.
                        Must start with \"/\" and have no trailing slash.
   - :static-resources  Classpath resource root(s) to serve as static assets
   - :static-dir        Filesystem directory (or directories) to serve as static assets
   - :watches           Vector of Watchable sources added to every page route.
                        Useful for top-level atoms that should trigger a re-render
                        on any page (e.g. a global config or feature-flags atom).
   - :middleware        Vector of Ring middleware fns applied inside the HTTP stack.
                        Each is (fn [handler] (fn [req] ...)).  Runs after Hyper's
                        built-in cookie, params, and session middleware, so your
                        middleware sees parsed :cookies, :params, :hyper/session-id,
                        and :hyper/tab-id.  Use this for auth, :hyper/env setup, and
                        other request-level concerns.  Middleware can also be applied
                        outside create-handler, but will not have access to parsed
                        cookies/params.  A redirect it returns for an action,
                        upload, navigation or event stream request sends the
                        tab to its Location with a full page load.
   - :render-middleware Vector of middleware fns applied to every page render.
                        Each is (fn [handler] (fn [req] ...)), identical to Ring
                        middleware.  Runs outermost (before per-route middleware).
                        Applied on both initial HTTP page loads and SSE re-renders.
   - :render-error      Function `(fn [error req] -> hiccup)` rendered in place
                        of a view whose render-fn threw.  May be a Var (e.g.
                        `#'my.app/error-page`) to pick up redefinitions without
                        restarting the server.  Defaults to
                        `hyper.render.error/minimal` (generic, production-safe).
                        Use `hyper.render.error/explain` in development to see
                        the message, ex-data, and full stack trace.
   - :not-found         Function `(fn [req] -> hiccup)` rendered when no route
                        matches, served as a full page with HTTP 404 (and over
                        SSE for client-side navigation).  May be a Var to pick
                        up redefinitions.  Defaults to
                        `hyper.render.error/not-found`; pass `nil` to disable
                        and fall back to reitit's plain-text 404.
   - :disconnect-grace-ms
                        How long (ms) a tab's state, signals, subviews,
                        watchers, and background workers are kept alive after
                        its SSE connection drops.  A reconnect within this
                        window seamlessly re-attaches a fresh renderer with no
                        state loss and no mount/unmount churn; only after it
                        elapses is the tab fully torn down.  Defaults to
                        180000 (3 minutes).
   - :heartbeat-ms      How often (ms) an idle SSE connection emits a keepalive
                        comment.  Keeps connections warm through reverse-proxy
                        idle timeouts and surfaces dead/half-open channels on
                        the next write (so the disconnect grace window can
                        start).  Defaults to 25000 (25s); pass nil or 0 to
                        disable.
   - :param-transformer Malli transformer used to decode route path and query
                        params from URL strings and to encode them into the URLs
                        Hyper builds.  Defaults to `default-malli-transformer`;
                        compose with it to add custom encodings.
   - :max-file-size     Max bytes allowed per uploaded file on the /hyper/upload
                        route; a larger file gets a 413.  Default: no limit.
   - :max-file-count    Max number of files allowed per upload request.
                        Default: no limit.
   - :upload-expires-in TTL (seconds) for upload temp files before they are
                        reaped.  Default 3600 (1 hour).  Move/stream :tempfile
                        to permanent storage in your handler.
   - :brotli            Brotli compression of pages, other string responses
                        and SSE streams: a map whose `:quality` (0-11,
                        default 5) is the compression quality, or false for
                        no compression.
   - :session           Map of session settings.  `:cookie` is a map of Ring
                        cookie attributes merged over the session cookie's
                        defaults: `:name` \"hyper-session\", `:path` \"/\",
                        `:http-only` true, `:max-age` 7 days and `:same-site`
                        :lax.  The cookie is `:secure` when the request came
                        over HTTPS (its scheme, or `X-Forwarded-Proto`), unless
                        `:secure` is given.  Each page load sets the cookie,
                        renewing its `:max-age`.

   Routes should use :get handlers that return hiccup (Chassis vectors).
   Hyper will wrap them to provide full HTML responses and SSE connections."
  ([routes app-state*]
   (create-handler routes app-state* {}))
  ([routes app-state* {:keys [watches head base-path middleware render-middleware render-error not-found render-guard
                              disconnect-grace-ms heartbeat-ms
                              max-file-size max-file-count upload-expires-in session]
                       :or   {render-error        render.error/minimal
                              not-found           render.error/not-found
                              render-guard        :warn
                              disconnect-grace-ms default-disconnect-grace-ms
                              heartbeat-ms        default-heartbeat-ms
                              upload-expires-in   3600}
                       :as   opts}]
   (br/check-setting (:brotli opts))
   (validate-sse-retry! (:sse-retry opts))
   (when-not (or (nil? session) (map? session))
     (throw (ex-info ":session must be a map, such as {:cookie {:same-site :strict}}."
                     {:session session})))
   (when-not (or (nil? (:cookie session)) (map? (:cookie session)))
     (throw (ex-info "The :cookie of :session must be a map of cookie attributes, such as {:same-site :strict}."
                     {:session session})))
   (let [base-path       (or base-path "")
         opts            (assoc opts
                                :base-path base-path
                                :datastar-url (resolve-datastar-url opts))
         page-wrapper    (page-handler app-state* opts)
         ;; Override only the genuine "no route matched" (404) case, leaving
         ;; reitit's 405/406 discrimination intact.  When :not-found is nil the
         ;; feature is disabled and reitit's plain-text default handler is used.
         default-handler (if not-found
                           (ring/create-default-handler
                             {:not-found (not-found-handler app-state* opts)})
                           (ring/create-default-handler))
         ;; Multipart middleware is scoped to the upload route only — action
         ;; POSTs and SSE must not be run through multipart parsing.  The
         ;; temp-file store streams each part to disk (Jetty streams the body),
         ;; so large uploads never buffer in heap.
         upload-mw       {:store          (temp-file/temp-file-store {:expires-in upload-expires-in})
                          :max-file-size  max-file-size
                          :max-file-count max-file-count}
         upload-route    (multipart-params/wrap-multipart-params
                           (upload-handler app-state*)
                           (into {} (remove (comp nil? val)) upload-mw))
         system-routes   [[(str base-path "/hyper/events") {:get (sse-events-handler app-state*)}]
                          [(str base-path "/hyper/actions") {:post (action-handler app-state*)}]
                          [(str base-path "/hyper/upload") {:post upload-route}]
                          [(str base-path "/hyper/navigate") {:post (navigate-handler app-state*)}]
                          [(str base-path "/hyper/cookies") {:post (cookies-handler app-state*)}]
                          [(str base-path "/hyper/components.js") {:get (components-js-handler app-state*)}]
                          [(str base-path "/hyper/components.js.map") {:get (components-js-map-handler app-state*)}]
                          [(str base-path "/hyper/squint-core.js") {:get (squint-core-js-handler app-state* (:tree-shake? opts))}]]
         ;; Store the routes source (Var or value) so title resolution can
         ;; always read the latest route metadata, even between router rebuilds.
         ;; Store global :watches so find-route-watches can prepend them to
         ;; every page route's watch list. Auto-watch :head if it's a Var.
         ;; Store base-path so actions and navigate can reference prefixed URLs.
         ;; :render-error is stored as-is (fn or Var); render-tab invokes it
         ;; via IFn so a Var picks up redefinitions on each call.
         _               (swap! app-state* assoc
                                :routes-source routes
                                :global-watches (vec watches)
                                :head head
                                :base-path base-path
                                :render-middleware (vec render-middleware)
                                :render-error render-error
                                :render-guard render-guard
                                :not-found not-found
                                :disconnect-grace-ms disconnect-grace-ms
                                :heartbeat-ms heartbeat-ms
                                :brotli (:brotli opts)
                                :open-when-hidden? (get opts :open-when-hidden? true)
                                :sse-retry (:sse-retry opts)
                                :tree-shake? (:tree-shake? opts)
                                :source-map? (:source-map? opts)
                                :param-transformer (or (:param-transformer opts)
                                                       routes/default-malli-transformer)
                                :session-cookie (merge state/default-session-cookie-opts (:cookie session)))
         initial-routes  (if (var? routes) @routes routes)
         initial-handler (build-ring-handler initial-routes app-state* page-wrapper system-routes default-handler)
         handler         (if (var? routes)
                           ;; Dynamic: rebuild router whenever the routes Var changes.
                           ;; Updating :router in app-state* notifies connected tabs via
                           ;; watch/setup-watchers! once the new router is in place.
                           (do
                             (add-watch routes [::routes-watch app-state*]
                                        (fn [_ _ old-routes new-routes]
                                          (when-not (identical? old-routes new-routes)
                                            (t/catch->error! {:id :hyper.error/routes-reload :catch-val nil}
                                                             (do
                                                               (t/log! {:level :info
                                                                        :id    :hyper.event/routes-reload
                                                                        :msg   "Routes changed, rebuilding router"})
                                                               (build-ring-handler new-routes app-state*
                                                                                   page-wrapper system-routes
                                                                                   default-handler))))))
                             (fn [req]
                               ((:ring-handler @app-state*) req)))
                           ;; Static: use the compiled handler directly
                           initial-handler)
         handler-with-mw
         (as-> handler h
           ;; User :middleware runs innermost — after cookies/params/wrap-hyper
           ;; are parsed, before routing.  Earlier entries wrap outermost (execute first).
           (wrap-middleware-redirects h middleware base-path)
           (h.ring.middleware/wrap-hyper h app-state*)
           (br/wrap-brotli h (:brotli opts))
           (keyword-params/wrap-keyword-params h)
           (params/wrap-params h)
           (cookies/wrap-cookies h)
           ;; Outermost, so a refused request reaches no parsing, session or
           ;; app middleware.
           (wrap-refuse-cross-site h base-path))]
     ;; Static middleware should be outermost so static requests avoid params/cookies.
     ;; Attach app-state* as metadata so start! can build a stop fn that cleans up.
     (with-meta (wrap-static handler-with-mw opts)
       {::app-state app-state*}))))

(defn- -do-stop
  "Stop the HTTP server and clean up all tab resources.
   Tears down the reaper, all watchers, renderer threads, SSE channels, and actions.

   Order matters: each tab's render loop runs *inside* a Jetty request's
   write-body-to-stream, so we must stop those loops (cleanup-tab! enqueues
   :shutdown, letting the loop return and its SSE request complete) BEFORE
   stopping Jetty.  Otherwise Jetty's graceful stop blocks on the still-open
   SSE requests and throws a TimeoutException."
  [server app-state*]
  (when app-state*
    (when-let [routes-source (:routes-source @app-state*)]
      (when (var? routes-source)
        (remove-watch routes-source [::routes-watch app-state*])))
    (when-let [reaper (:reaper @app-state*)]
      ((:stop! reaper))
      (swap! app-state* dissoc :reaper))
    (let [tab-ids (keys (:tabs @app-state*))]
      (doseq [tab-id tab-ids]
        (cleanup-tab! app-state* tab-id))
      (t/log! {:level :info
               :id    :hyper.event/server-stop
               :data  {:hyper/tab-count (count tab-ids)}
               :msg   "Hyper server stopped"})))
  (when server
    ;; Open SSE connections can make graceful stop hit its StopTimeout and throw;
    ;; the server is stopped regardless, so swallow it (:catch-val) instead of
    ;; letting a benign stop timeout propagate out of stop!.
    (t/catch->error! {:id :hyper.error/server-stop :catch-val nil}
                     (jetty/stop-server server))))

(defn start!
  "Start the HTTP server with the given handler.

   handler: Ring handler (created with create-handler)
   options:
   - :port            - Port to run on (default: 3000)
   - :stop-timeout-ms - Jetty graceful-stop timeout (default 1000).

   A tab's SSE render loop blocks its thread in write-body-to-stream for the
   connection's whole lifetime, so the threading setup matters:

   - Sync mode (not :async?): Jetty dispatches each request off the selector
     onto a worker thread.  In async mode the streaming body-write is driven on
     a selector thread, and Jetty has only ~cores/2 of them, so a handful of
     open SSE tabs pins every selector and new connections can't be read (page
     loads hang).  We flush the OutputStream ourselves in send-sse!, so sync
     mode still streams incrementally.
   - QueuedThreadPool + a virtual-threads executor: Jetty's I/O
     (acceptors/selectors) stays on platform threads, while request handling
     (and thus the blocking render loop) is dispatched onto a virtual thread —
     so each connected tab costs one virtual thread, not a platform one.

   Returns a stop function. Call (stop-fn) or pass to stop! to shut down
   the server and clean up all tab resources (renderer threads, watchers, actions)."
  [handler {:keys [port stop-timeout-ms]
            :or   {port 3000 stop-timeout-ms 1000}}]
  (let [app-state* (::app-state (meta handler))
        pool       (doto (org.eclipse.jetty.util.thread.QueuedThreadPool.)
                     (.setName "hyper-jetty")
                     (.setVirtualThreadsExecutor
                       (java.util.concurrent.Executors/newVirtualThreadPerTaskExecutor)))
        server     (jetty/run-jetty handler
                                    {:port         port
                                     :async?       false
                                     :join?        false
                                     :thread-pool  pool
                                     ;; Shorten Jetty's 30s default StopTimeout so stop!
                                     ;; returns promptly (matters for REPL restarts).
                                     :configurator (fn [^org.eclipse.jetty.server.Server s]
                                                     (.setStopTimeout s (long stop-timeout-ms)))})]
    ;; Start the disconnect-grace reaper so tabs detached past their grace
    ;; window are fully torn down.
    (when app-state*
      (swap! app-state* assoc :reaper (start-reaper! app-state*)))
    (t/log! {:level :info
             :id    :hyper.event/server-start
             :data  {:hyper/port port}
             :msg   "Hyper server started"})
    (partial -do-stop server app-state*)))

(defn stop!
  "Stop the HTTP server and clean up all resources."
  [stop-fn]
  (when stop-fn
    (stop-fn)))
