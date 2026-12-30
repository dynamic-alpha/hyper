# Changelog

## Unreleased

### Bug Fixes

- SSE render errors - Render errors over SSE (including `AssertionError`,
  `:title`/`:head`/serialization errors, non-3xx Ring responses, and partial
  renders) now always invoke `:render-error`, clear `navigating?*`, and keep
  watches alive so the page recovers when a watch or cursor updates.

## 0.5.0 — 2026-12-29

### Upgrading

- Pages load Datastar v1.0.5 by default. Update a self-hosted
  `:datastar-url` to v1.0.5.
- `h/expr` returns an expression object instead of a string. An attribute
  renders it, and an `h/action`, as `return (<expression>)`, which needs
  Datastar v1.0.5 or later. `str` returns the expression.
- Multiple `h/expr` forms compile as one `do` instead of joining with `;`.
- Page responses are brotli-compressed at quality 5 instead of 11, the same
  quality as the event stream. Large pages are sent much sooner and are
  somewhat larger. `:brotli {:quality 11}` restores the old page quality, but
  also applies it to the event stream, where it is much slower.
- In a page, a hiccup vector headed by a fn is now a view: `[f a b]` calls
  `f` with `a` and `b` as one instance of the view (see Features). Before,
  Chassis called `(f)` and rendered `a` and `b` after it. Write `(f)` as its
  own child to keep that. `defc` components are still called as before.
- `h/reactive` regions are views. `h/watch!` in a region's body makes the
  source a dep of the region, so a change re-renders the region alone. Before,
  it watched the source for the page, and a change re-rendered the page. An
  `h/spawn!` worker started in a region's body stops when the region goes
  away, instead of when the page does.
- An `h/reactive` region with a `:key` whose root element has an `:id` keeps
  that id. Before, an id derived from the key replaced it.
- A binding in `h/expr` shadows a render local of the same name, also in
  `@x`, `(:kw x)`, `reset!` and `swap!`. Before, the render value was used,
  or the JS was invalid.
- Calling a render local in `h/expr`, as in `(name x)` with a local `name`
  around the `expr`, throws at compile time. Before, it called the client
  function `name`. Rename the local, or call `clojure.core/name` or
  `js/name`.
- Signal names convert between keywords and camelCase as Datastar converts
  them: only a hyphen before a lowercase letter becomes an uppercase letter.
  A kebab-case keyword such as `:user-id` is `$userId` as before. A name
  with an underscore or a digit keeps it: a request key `user_id` reads as
  `:user_id` and `item2Name` as `:item2-name`. Before, they read as
  `:user-id` and `:item-2-name`, not as the user wrote them. The keys in a
  signal's value and the field names of an upload convert the same way.

### Features

- Browser locals in actions - An `h/action` nested in `h/expr` sends the
  browser locals its body uses and binds them on the server:
  `(h/expr (let [q evt.target.value] (h/action (search! q))))`. A browser
  local in the action's options throws.
  `hyper.test/test-action` accepts `:locals` to supply them in tests.

- Views - A fn heading a hiccup vector, as in `[order-row {:key id :order
  order}]`, is a view: an instance with the page's form-1 / form-2 / form-3
  lifecycle, called with the vector's current args on every render. A source
  passed to `h/watch!` in a view is a dep of that view alone, so a change
  re-renders only it; in form-2 setup it is watched before the view first
  renders. Instances are identified by `:key` or position within the page,
  region or view that draws them, and unmount when no longer drawn, removing
  their watches and stopping their `h/spawn!` workers.

- Render middleware lifecycle - `:render-middleware` functions now participate
  in the same form-1 / form-2 / form-3 lifecycle ladder as page handlers.
  Each middleware layer is mounted independently for the route prefix where it
  was declared (or the whole tab for handler-level middleware), so its form-2
  setup, form-3 `:mount`/`:unmount`, and mount-scoped `h/watch!`/`h/spawn!`
  subscriptions stay alive across sibling route navigations and tear down when
  its prefix path parameters change, when leaving its route group, or on tab
  disconnect.

- Brotli quality - `create-handler` takes `:brotli`, the compression quality
  for both page responses and the event stream:
  `(h/create-handler routes :brotli {:quality 6})`. The quality is from 0 to
  11 and defaults to 5. `:brotli false` turns compression off.

- Testing - `hyper.test/test-page` takes `:env`, the environment that `h/env`
  reads: `(ht/test-page my-page {:env {:db db}})`. It is stored on the tab, so
  actions run with `test-action` and later renders that share `:app-state`
  read it too. Before, `:hyper/env` passed in `:req` reached only the render,
  and `h/env` in `test-action` gave nil.

- Reconnecting - `:sse-retry` sets how the event stream is retried, with
  Datastar's retry options as Clojure data, merged over the defaults
  `{:retry :always :retry-max-count ##Inf}` (using Datastar's exponential
  backoff of 1s, 2× scaler, 30s cap):
  `(h/create-handler routes :sse-retry {:retry-interval 2000})`. A key set to
  nil uses Datastar's own default. Invalid options throw at handler creation.

- `h/connection-retries*` - Client-only integer signal counting SSE reconnect
  attempts since the stream was last opened (`0` while healthy), for progress
  UI or reacting on the first retry before `connection*` flips to
  `:reconnecting`.

### Performance

- Many regions - A render with many `h/reactive`, `h/async` or view regions
  no longer slows down with the square of their number. Each region compared
  every region id the render had registered so far to find its own, so a page
  with 1000 regions took about 50 ms per render, several times longer than it
  now does.

- Region overhead - Each `h/reactive` or view region costs about 40% less
  per render. A page with 1000 regions renders in about 3.7 ms instead of
  6–7 ms. Most of the time went to a reflective call on every dep, and to
  separate thread bindings for each region's state.

- Nested regions - A page writes its HTML once. Before, each `h/reactive` or
  `h/async` region also wrote its whole body to HTML for a cache nothing read,
  so content inside N nested regions was escaped N+1 times per render.

- Single-commit full renders & nested partial dedup - Full renders now batch
  all `h/reactive` / `h/async` subview registrations, page cursor paths, and
  recorded render actions into a single `app-state*` swap (avoiding $O(R)$
  cross-tab watcher wakeups per render), and partial renders skip inner dirty
  regions whose enclosing region is already dirty in the same batch.

- Per-path cursor tracking - `render-tab` now tracks which `tab-cursor`,
  `session-cursor`, and `global-cursor` paths are dereferenced outside of
  enclosing `h/reactive` / `h/async` `:deps`. Mutating a cursor used only as
  an `h/reactive` or `h/async` dep now triggers only a partial render of that
  region (no full page re-render), and writing an unread cursor triggers no
  render.

- Signal-only SSE patches - Writing to a plain `h/signal` now sends only a
  `datastar-patch-signals` SSE event without triggering a full page re-render
  (and coexists with partial `h/reactive` renders without upgrading them to a
  full render).

- Route index - The route-name index is compiled once into the router at
  `create-handler` time (and rebuilt when a routes Var changes) instead of
  constructing a new `reitit.core/router` on every `h/navigate` link and
  render.

### Bug Fixes

- `def` vars in `h/expr` - Non-function Clojure `def` vars (unqualified or
  qualified constants such as CSS class strings, maps, vectors, numbers, and
  booleans) now splice at runtime in `h/expr` (including map-key and value
  positions), matching lexical locals and respecting browser-local shadowing.
  Calling a `def` value var in `h/expr` fails at compile time. Before, a
  `def` var compiled to an unbound JS identifier and threw a `ReferenceError`
  in the browser.

- Blocking deps in regions - `h/reactive`, `h/async`, views, and route
  `:watches` now snapshot `IBlockingDeref` dependencies with non-blocking
  3-arg `deref` (and check `realized?` on `IPending` sources) instead of
  blocking 1-arg `deref`. A region whose dependency implements
  `IBlockingDeref` and reads it with `(deref dep 0 ::pending)` now renders
  its placeholder immediately instead of blocking for the full computation.

- Lazy page content - The lazy parts of a page's hiccup (`for`, `map`, fns and
  derefs) are evaluated within the page's error boundary. An exception in one
  now renders the error page. Before, it failed the render.

- Setup actions - An `h/action` made in a form-2 page's setup (or a form-3
  `:mount`) keeps its own id on later renders. Before, the first action the
  render fn made took the same id from the second render on, so clicking
  either button could run the other's action.

- Route watches - A change to a route `:watches` source made while the page
  renders, such as during the first render after navigating to the route, now
  re-renders the page. Before, the change was lost and the page kept the old
  value.

- Watches on first load - A change to a source watched with `h/watch!` in a
  page's form-2 setup, or to a route `:watches` source, made while the page's
  first render over the event stream runs now re-renders the page. Before, the
  change was lost and the page kept the old value.

- Deferred content in regions - Lazy seqs (`for`, `map`), fns, derefs,
  eductions and alias elements in an `h/reactive` or `h/async` body, and fn
  and deref attribute values, are evaluated inside the region, once per
  render. A region created in a `for` is now a child of the region around it,
  so a partial render of the parent removes it when it is no longer drawn. A
  cursor read in them is covered by the region's deps instead of triggering a
  full render. An `h/action` or `h/reactive` in a fn child keeps the same id
  between full and partial renders, and no longer fails with "Duplicate region
  id". `hyper.test/test-page`'s `:body` shows these evaluated.

- Actions in child reactive regions - An `h/action` (or an `h/expr`
  referencing one) created in a page or parent `h/reactive` region and passed
  into a child `h/reactive` region now stays clickable after the child
  region partially re-renders.

- Component attributes - An `h/expr` or `h/action` passed as a `defc`
  attribute renders as `return (<expression>)`, the same as any other
  attribute, instead of as JSON.

- Nested regions - A region whose body is only another region (an
  `h/reactive` or `h/async` with nothing around it) no longer fails with
  "Duplicate region id". Each region now gets its own element and keeps its
  own id. Before, with `:key`s, the outer region's id replaced the inner
  region's id. The outer region is wrapped in a div.

- Region wrappers - The div Hyper wraps a region's body in (when the body is
  a seq, text, nil, or another region) is now `display: contents`, so it no
  longer affects flex or grid layout. Browser tests that wait for such a
  region's element to be visible need to wait for its children instead.

- clj-kondo hooks - `defc` segments are linted as ClojureScript, so
  `this-as`, `js-obj` and `array` resolve. This takes a clj-kondo release
  with `:clj-kondo/lang` support. Older versions lint the segments as before.

- Default imports - `alias/default` in a `defc` with `:require` compiles to
  `alias.default` again instead of `alias.default$`.

- Large components - A `defc` with more than 64KB of compiled JavaScript or
  about 2000 source map segments no longer fails to compile.

- Signal paths - A signal whose path has a digit after a letter, as
  `(h/signal [:rows :r0 :vin] "")`, reads the value the client sends. Before,
  the client's value arrived under `:r-0`, so an action read the default and
  a patch could reset what was typed to the default.

- Server restarts - A page whose event stream ends, as when its server stops
  or restarts or a proxy closes the stream, reconnects on its own a second
  later with exponential backoff (up to 30s), and never gives up. When the
  server no longer has its tab, the page reloads into a new one. Before, such
  a page stayed disconnected and its clicks did nothing until it was reloaded
  by hand, and Datastar gave up retrying a server that was down for longer
  than a few minutes.

- `connection*` - It is `:open` once the server accepted the stream, sending
  its first event, stays `:open` across a clean reconnect, turns
  `:reconnecting` once a reconnect fails, and transitions to `:closed` when a
  stream ends without retrying (such as under `:sse-retry {:retry :never}`).
  `h/reconnect` now re-runs `<body>`'s `data-init` immediately so manual
  reconnects keep `connection*` in sync. Before, `connection*` was `:open` as
  soon as a request started, stayed `:reconnecting` after Datastar reconnected
  on its own, and never reached `:closed`.
  The stream's first event is named `datastar-hyper-connected` instead of
  `connected`, so that Datastar (and the WebKit SSE shim) passes it on to the
  page.

## 0.4.0 — 2026-11-16

### Upgrading

Nothing in the documented API was removed, but sessions now behave as
intended, which an app may notice:

- Sessions end. A session is removed once its last tab has been gone for the
  disconnect grace period (`:disconnect-grace-ms`, 3 minutes by default), so
  `h/session-cursor` data no longer outlives a person's tabs. Restore what
  must last longer, such as sign-in, from your own cookie (see
  `wrap-rehydrate-session` in the README), or raise `:disconnect-grace-ms`.
- Tabs belong to their session. A tab's actions, uploads, navigations and
  event stream are refused once its session cookie is cleared or replaced,
  and a session cookie the server does not hold gets a new session id. Sign
  people in with `rotate-session!` and out with `end-session!` (see Features).
- The session cookie is now `SameSite=Lax`, and `Secure` over HTTPS, and only
  page responses set it. A cross-site POST, such as an OAuth or SAML
  `form_post` callback, arrives without it; an app embedded in another site's
  iframe needs `:session {:cookie {:same-site :none}}`.
- Hyper's own endpoints refuse requests whose `Sec-Fetch-Site` header is
  `same-site` or `cross-site`.
- Render middleware always receives rendered hiccup (or a Ring response) from
  the handler. It no longer sees a page's render function or view on the
  page's first render.
- A write through `h/session-cursor` to a session that no longer exists is
  dropped, with a `:hyper.warn/session-cursor-write-dropped` warning.
- `hyper.server/wrap-hyper-context` is replaced by
  `hyper.ring.middleware/wrap-hyper`, which takes the handler first.

### Features

- Signing in and out - Actions can rotate or end their session with
  `effects/rotate-session!` and `effects/end-session!`, and routes (an OAuth
  or SSO callback, a magic link, a form post) with `hyper.ring`:
  `(-> (redirect "/") (h.ring/rotate-session! req))`. Rotating gives the
  session a new id and keeps its data; its open pages reconnect a second or
  two later with the new cookie and keep their tab state, while a page
  elsewhere holding the old id gets a fresh session. Ending removes the
  session and deletes its cookie, and its open pages reload into a fresh
  session. Both take effect once the action or response is done, so a
  sign-in form posted or a link clicked from a Hyper page lands on its
  redirect target.
  `hyper.test/test-action` reports them as `:session` (`:end` or `:rotate`)
  in its `:effects`.

- `hyper.ring` - `h.ring/session-id` gives the request's session id when the
  server holds that session, and `h.ring/endpoint` tells Hyper's own requests
  (`:action`, `:upload`, `:navigate`, `:events`) apart from page and app
  routes. A route outside `create-handler` uses `hyper.ring` by wrapping
  itself in `(-> route (hyper.ring.middleware/wrap-hyper app*))`, with the
  atom passed to `create-handler` as `:app-state`.

- Session cookie options - `create-handler` takes `:session {:cookie {...}}`,
  Ring cookie attributes merged over the session cookie's defaults,
  including `:name`: `(h/create-handler routes :session {:cookie {:name "sid"
  :same-site :strict}})`. Every page load sets the cookie again, so it
  expires 7 days after the last visit rather than the first.

- `h/run-in-tabs!` - Runs a function in every open tab, or in those where a
  predicate is true, with each tab's context, from an action or a background
  thread: `(h/run-in-tabs! app* #(= user-id (:id @(h/session-cursor :user)))
  effects/end-session!)`. Its effects act on each tab, including cookies.
  `effects/rotate-session!` throws in it: rotate in the person's own action
  or route, so only their browser gets the new id.

- Middleware redirects - A redirect that `:middleware` returns for an action,
  upload, back/forward navigation or event stream request sends the tab to
  its `Location` with a full page load, so middleware can refuse a request
  with `(ring.util.response/redirect "/sign-in")`. A redirect on a page load
  stays a redirect.

- Testing - `hyper.test/test-action` takes the signal values the client sends
  with an action: `(ht/test-action result "send" {:signals {:draft "Which
  funds?"}})`. A signal not given reads as its default value. Before, it gave
  its `"$name"` expression.

### Bug Fixes

- Sessions - A tab belongs to the session it was loaded in: its actions,
  uploads, navigations and event stream are refused once the session cookie
  is cleared or replaced, so signing a person out stops their open tabs.
  Before, any request naming the tab ran.

- Session and tab leaks - Sessions were never removed, and every request
  could leave a tab behind. Now a session is removed a grace period after
  its last tab, or after it was left with no tabs; a page whose event stream
  never connects (bots, link previews, `curl`) is removed after the grace
  period; a route returning a Ring map (an API route, a redirect) leaves no
  tab or new session behind; and a late session-cursor write or render no
  longer brings a removed session back.

- Reconnecting - A page whose tab the server no longer has (after a server
  restart, a grace period that ran out, or an ended session) now reloads
  itself when its event stream reconnects. Before, it stayed at
  "reconnecting" until reloaded by hand. Pages of one browser loaded at the
  same time without a session now end up in one session.

- Reaping - A tab whose event stream connects just as its grace period runs
  out is either kept, with its state, or reaped with its stream ended and the
  page reloaded. Before, the reaper could tear the tab down while its stream
  was attaching.

- Cross-site requests - Hyper's actions, uploads, navigations, event streams
  and cookie requests answer a request whose `Sec-Fetch-Site` is `same-site`
  or `cross-site` with a 403, before the app's `:middleware` runs. This needs
  no configuration behind a proxy. Page routes are not affected.

- Render middleware - A layout middleware that wraps the handler's result now
  works with form-2 and form-3 pages. Before, the page's render function or
  view ended up inside the hiccup and the render failed. A page's setup or
  `:mount` runs once, even when middleware calls the handler twice.

- Reactive regions - A region drawn again with different deps now watches its
  new deps and releases the old ones, in any order; before, it kept watching
  the deps it was first drawn with. A region's re-render removes the nested
  regions it no longer draws, a nested region without a `:key` keeps its id,
  a region listing the same source twice releases it, and a region whose deps
  change while its tab is disconnected keeps its watches until it
  reconnects.

- clj-kondo hooks - `h/reactive` and `h/async` accept deps given as a symbol
  or an expression, such as `(h/reactive deps ...)`. A map, keyword, string,
  number, boolean or nil in place of deps is still reported.

- `execute-script!` - A script for a tab whose connection dropped is sent
  when it reconnects. Before, it was dropped.

## 0.3.0 — 2026-11-14

### Breaking Changes

#### `:datastar-script` is replaced by `:datastar-url`

*BREAKING*: `create-handler` no longer takes hiccup for the Datastar script
tag. Pass the URL of Datastar's ES module bundle instead. Hyper adds the tag
itself and imports Datastar from the same URL to register its action.

```clojure
;; before
(h/create-handler routes
                  :datastar-script [:script {:type "module" :src "/js/datastar.js"}])

;; after
(h/create-handler routes
                  :datastar-url "/js/datastar.js")
```

- Passing `:datastar-script` now throws when the handler is created.
- The tag can no longer be suppressed with `nil`.
- `hyper.server/default-datastar-script` is replaced by
  `hyper.server/default-datastar-url`.

If you did not set `:datastar-script`, nothing changes.

#### Actions are sent through Hyper's own queue

*BREAKING*: actions no longer use one Datastar `@post` each. They go through
`@hyperAction`, which posts a tab's actions to `/hyper/actions?tab-id=…`. The
server runs them one at a time, in the order they were made, each against the
render it was made on. See [How actions run](Readme.md#how-actions-run).

- A single action can no longer be posted to `/hyper/actions?action-id=…`.
- `window.hyper.encodeClientParams` and `hyper.actions/execute-action!` are
  removed.
- A slow action now holds up the tab's later actions. Move long-running work to `h/spawn!`.

### Features

- Ordered actions - Actions now run one at a time, in the order they were
  made, making them more consistent with user expectations and the state they
  operate against.
- Expanded Squint - Better support for Clojure expressions in `h/expr`, with a
  bundle served by Hyper. Use `:tree-shake?` for smaller bundles that only ship
  the code your components and expressions depend on.
- Custom Datastar URL support - Point Hyper at an arbitrary endpoint via
  `:datastar-url`.
- Easier component debugging - `:source-map?` option for `create-handler` to
  generate source maps.
- `navigating?*` signal to know when a route is changing.
- Support for multiple elements being returned from `h/reactive` and
  `h/async`.
- `:param-transformer` - Option for `create-handler` that controls how route
  parameters are read from URLs and written back into links. Defaults to
  Malli's string transformer.

### Bug Fixes

- Route params - Parameters now stay the same across links, page loads and
  back/forward navigation.
- Signals - A value set by the server is no longer overwritten by an action
  made just before it.
- `h/route` - Works inside actions, and reflects route changes made earlier in
  the same action.
- Local signals - Signals declared during a partial re-render now work without
  waiting for a full render.
- `h/spawn!` - Calling it from an action now starts a new worker every time.
- Client params - Params written with multi-statement `h/expr` forms no longer
  cause a syntax error.
- `h/expr` - `=`, `str` and boolean operators now compile correctly.
- Live reload - Now picks up form-2 and form-3 render functions.
- `server/start!` - The `:stop-timeout-ms` option is now respected.
- `connection*` - Now set correctly on page load.
- Parameter validation - Invalid route parameters now return a readable error.

## 0.2.2 — 2026-07-14

### Bug Fixes
- Preserve explicit nil in cursor default init

### Build
- Gate Clojars release on CI

## 0.2.1 — 2026-07-10

### Bug Fixes

- Fix missing request context bindings in teardown and partial renders

## 0.2.0 — 2026-07-10

### Bug Fixes
- Don't drop cursor writes made during flush

### Refactoring

#### Consolidating into hyper.core

*DEPRECATION*: You should no longer require `hyper.protocols` or `hyper.client-params` directly.

Maps the following into `hyper.core` directly:

- `action-name` — wraps `context/*action-name*`
- `route` — wraps `(:hyper/route *request*)`
- `Watchable` — re-export of `hyper.protocols/Watchable`
- `client-param` — re-export of `hyper.client-params/client-param` multimethod

## 0.1.1 — 2026-07-09

### Build
- Add bb release task and drop git-cliff header

### Documentation
- Note pre-1.0 breaking-change policy

### Deps
- Pin squint via maven

## 0.1.0 — 2026-07-09

Initial public release.
