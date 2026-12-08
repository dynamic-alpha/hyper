(ns ^:no-doc hyper.watch
  "Internal-state reactivity for hyper tabs.

   Two responsibilities live here:

   - The **app-state watcher** (`setup-watchers!`): a single watch on
     `app-state*` that triggers a re-render when this tab's global / session /
     tab / route / signal state changes.  This is the cursor & signal
     reactivity primitive.

   - **Source reference counting** (`retain-source!` / `release-source!`):
     shared by `hyper.subview`, which now owns ALL external-source watching
     (reactive regions, user `h/watch!`, route-level `:watches`, and the
     framework routes/head Var + component-registry watches).  When the last
     consumer releases a source its `-dispose` is called."
  (:require [hyper.protocols :as proto]))

;; ---------------------------------------------------------------------------
;; Source reference counting (shared with hyper.subview)
;; ---------------------------------------------------------------------------

(defn retain-source!
  "Increment the reference count for a watched source."
  [app-state* source]
  (swap! app-state* update-in [:source-refcounts source] (fnil inc 0))
  nil)

(defn release-source!
  "Decrement the reference count for a watched source.  When the count
   reaches zero, calls -dispose and removes the refcount entry."
  [app-state* source]
  (let [new-state (swap! app-state* (fn [state]
                                      (let [n (dec (get-in state [:source-refcounts source] 1))]
                                        (if (pos? n)
                                          (assoc-in state [:source-refcounts source] n)
                                          (-> state
                                              (update :source-refcounts dissoc source))))))]
    (when-not (contains? (:source-refcounts new-state) source)
      (proto/-dispose source)))
  nil)

;; ---------------------------------------------------------------------------
;; App-state watcher (global / session / tab / route / signals paths)
;; ---------------------------------------------------------------------------

(defn- any-path-changed?
  [old-state new-state paths]
  (boolean
    (some (fn [p]
            (not= (get-in old-state p) (get-in new-state p)))
          paths)))

(defn catch-up-page-paths!
  "Trigger a full render of `tab-id` when a write to a newly tracked page
   cursor path was missed.

   The watcher below only reacts to paths in the tab's committed
   `:page-cursor-paths`.  A render that reads a path for the first time
   commits it at its end, so a write to it while the render runs is missed:
   the render did not see it and the watcher was not yet looking.  Called
   with the `[before after]` states of the commit swap and `paths` the render
   read: for each path `before` did not track, `(seen path)` (the value the
   render read) is compared with its value in `after`.  Paths already
   tracked were watched throughout, and a nil `before` set means the
   watcher's coarse fallback caught every write.  No-op without an attached
   renderer."
  [tab-id seen [before after] paths]
  (let [tracked (get-in before [:tabs tab-id :page-cursor-paths])]
    (when (and seen (some? tracked))
      (when-let [trigger-render! (get-in after [:tabs tab-id :renderer :trigger-render!])]
        (when (some (fn [p] (not= (seen p) (get-in after p)))
                    (remove (set tracked) paths))
          (trigger-render!))))))

(defn setup-watchers!
  "Setup a single watcher on app-state that triggers re-renders when
   global, session, tab, or route state changes for this tab, and triggers
   `trigger-signal-patch!` (defaulting to `trigger-render!`) when only the
   tab's signals changed.

   When the tab has recorded `:page-cursor-paths` (from `render-tab`), only
   changes to those page-level cursor paths trigger a full render — cursors
   read exclusively inside `h/reactive` / `h/async` regions are handled by
   their region watches, and unread cursors trigger nothing.  Before the first
   render (`:page-cursor-paths` nil), falls back to diffing the coarse
   `:global`, session `:data`, and tab `:data` maps.

   The session is the tab's current one: a session that gets a new id is
   followed, and re-renders the tab so its actions use the new id.
   Route URL sync is handled client-side via MutationObserver on data-hyper-url.

   External-source watches (routes/head Vars, component registry, user
   `h/watch!`, route-level `:watches`) are not managed here — they are subviews
   (see `hyper.subview`), wired/torn down through the subview lifecycle."
  ([app-state* tab-id trigger-render!]
   (setup-watchers! app-state* tab-id trigger-render! trigger-render!))
  ([app-state* tab-id trigger-render! trigger-signal-patch!]
   (let [watch-key         (keyword (str "render-" tab-id))
         global-path       [:global]
         session-id-path   [:tabs tab-id :session-id]
         session-data      (fn [state]
                             (let [sid (get-in state session-id-path)]
                               (get-in state [:sessions sid :data])))
         tab-path          [:tabs tab-id :data]
         route-path        [:tabs tab-id :route]
         signals-path      [:tabs tab-id :signals]
         signal-writes-key [:tabs tab-id :signal-writes]
         tracked-key       [:tabs tab-id :page-cursor-paths]]
     (add-watch app-state* watch-key
                (fn [_k _r old-state new-state]
                  (let [route-changed?   (let [old-route (get-in old-state route-path)
                                               new-route (get-in new-state route-path)]
                                           (and new-route (not= old-route new-route)))
                        session-rotated? (not= (get-in old-state session-id-path)
                                               (get-in new-state session-id-path))
                        tracked          (get-in old-state tracked-key)
                        cursors-changed? (if (some? tracked)
                                           (any-path-changed? old-state new-state tracked)
                                           (or (not= (get-in old-state global-path)
                                                     (get-in new-state global-path))
                                               (not= (session-data old-state)
                                                     (session-data new-state))
                                               (not= (get-in old-state tab-path)
                                                     (get-in new-state tab-path))))
                        full-changed?    (or route-changed?
                                             session-rotated?
                                             (and (:router new-state)
                                                  (not (identical? (:router old-state)
                                                                   (:router new-state))))
                                             cursors-changed?)
                        sig-changed?     (or (not= (get-in old-state signals-path)
                                                   (get-in new-state signals-path))
                                             (not= (get-in old-state signal-writes-key)
                                                   (get-in new-state signal-writes-key)))]
                    (cond
                      full-changed? (trigger-render!)
                      sig-changed?  (trigger-signal-patch!))))))
   nil))

(defn remove-watchers!
  "Remove the app-state watcher for a tab."
  [app-state* tab-id]
  (remove-watch app-state* (keyword (str "render-" tab-id)))
  nil)
