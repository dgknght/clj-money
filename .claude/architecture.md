# clj-money Architecture

## Tech Stack
- **Language:** Clojure 1.12 (backend), ClojureScript (frontend)
- **Web:** Ring + Reitit
- **Databases:** PostgreSQL (via next.jdbc), Datomic (peer and client modes)
- **Frontend:** Reagent + React 18
- **Build:** Leiningen

## Directory Layout

```
src/clj_money/
  api/           # Server-side route handlers (.clj) + ClojureScript clients (.cljs)
  authorization/ # allowed? and scope multimethods per entity
  db/
    sql/         # SQL multimethods: entity-keys, before-save, after-read
    datomic/     # Datomic multimethods: deconstruct, after-read
  entities/      # clojure.spec definitions + business rules
  import/        # Data import logic
  prices/        # Price fetching
  views/         # ClojureScript Reagent views
  web/           # Ring server, middleware, routing

resources/
  migrations/          # Flyway SQL migration files
  datomic/schema/      # Datomic schema EDN files

test/clj_money/        # Mirrors src structure, _test suffix
```

## UI Elements (`views/`)

Each UI element lives in a namespace named for it, and an element that's
used from more than one place owns its interface: the caller supplies the
state and arguments the element asks for, rather than the element reaching
into the caller's page state (issue #281).

- `views/transactions/form.cljs` - the form for entering or editing a
  transaction. The caller holds the transaction in an atom (or cursor),
  prepared with `prepare-for-edit`, and renders
  `[transaction-form transaction :account ... :on-save ... :on-cancel ...
  :on-delete ...]`. `:account` is the account the simplified form shows it
  from. `:choose-account? true` adds an Account field to the simplified form,
  for a new transaction started with a nil `:transaction/account`. The form
  saves (accepting a transaction pending review) and deletes it itself; the
  callbacks decide what happens next. The Accounts register renders it in
  place, or in a modal while reconciling. Beneath the fields,
  `views/transactions/balance_warning.cljs` warns when the transaction would
  leave an account outside its balance thresholds as of its date
  (`accounts/change-breach`: below `:account/minimum-balance`, above
  `:account/maximum-balance`, or below zero for an asset account without a
  minimum); the accounts list marks accounts whose current balance is
  outside them (`accounts/threshold-breach`)
- `views/transactions/page.cljs` - `/transactions/:id`, a page that loads one
  transaction into the form, to open a transaction from anywhere (search
  results, the scheduled transactions just created, the Review page).
  Link to it with `path` (`:account-id` picks the account it's shown from).
  `/transactions/new` enters a new one, with the user choosing the account; its route is defined first, because secretary
  uses the first route that matches. Saving, deleting or cancelling goes back
  in the browser history. It doesn't require `accountant`, so the namespaces
  that link to it stay loadable by the client tests
- `views/transactions/calendar.cljs` - `/calendar?view=month|week&date=...&tags=a,b`,
  the transactions a month or a week at a time, with the amount spent each
  day. The dates and spending come from `clj-money.calendar` (cljc, tested
  on both sides); spending is the net of the items in expense accounts.
  `tags` narrows it to transactions with an item in an account with any of
  those user tags (`cal/tagged`); spending then counts only the tagged
  expense items, or all of a transaction's expense items when none is
  tagged (it matched through, say, a tagged credit card). Changing the tags
  filters in place and updates the URL with `history.replaceState`
- `views/trades/form.cljs` - the form for entering a trade (buy, sell,
  transfer, or reinvested dividend). The caller holds the trade in an atom,
  started with `new-trade` or `new-dividend` (from the account it's entered
  from), and renders `[trade-form trade :commodities ... :on-save ...
  :on-cancel ...]`. The form saves the trade itself; with "Save and add
  another" checked, it starts the next trade in the atom after `:on-save`
- `views/accounts/page.cljs` - `/accounts`. Holds the state the page's
  elements share (`page-state`) and decides which are shown. Its elements
  live in `views/accounts/`: `list` (the accounts table; deletes and
  reindexes itself, calls back for the rest), `filter` (its options, and
  `account-filter-fn`), `form` and `bulk_edit` (atom in, `:on-save` /
  `:on-cancel` out, sharing the `tags` input), `allocation` (loads the
  trading account's lots, to estimate the gain or loss of each sale), `lots` (loads
  its own lots and prices), `fund_transactions`, `tradable` (the lots and
  transactions tabs), `register` (the account's items, with the buttons
  beneath them as callbacks), `attachments` and `transaction_export` (issue
  #423: options in, a CSV download out, from
  `GET /api/accounts/:account-id/transaction-items/export`, which
  `api/transaction_exports.clj` builds; `export` is a reserved word in
  JavaScript, so the namespace can't be named that). `items` loads the account's
  transaction items into the page state, for the register, the fund
  transactions table and `views/reconciliations.cljs`. The register,
  tradable tabs and reconciliation views still take the page state, since
  they're only used here. An account's Reconciliations button links to the
  reconciliations page (`recs/list-path`)
- `views/budgets.cljs` - `/budgets`. Each budget in the list, and a
  budget's details, have an Export button (issue #425) that downloads
  `GET /api/budgets/:id/export` (`api/budget_exports.clj`, HTTP only). The
  CSV comes from `budgets/export.clj`, built from the same `budgets/render` sections the details table shows: grouped by the
  entity's budget tags when any budgeted account carries one (as the budget
  report does), otherwise into income and expenses. Both CSV exports save
  their download with `object-url/download`
- `views/reconciliations/page.cljs` - `/reconciliations` (issue #209). Lists
  the entity's reconciliations (`GET /api/entities/:entity-id/reconciliations`),
  or one account's, chosen in a filter offcanvas or given as `?account-id=`,
  optionally by status and within a range of end-of-period dates. The filter is applied
  (copied to `:applied-filter`, without the form's validation state) only
  when the user clicks Refresh; responses are matched to the latest read by
  `:request-id`, not by the filter, which form validation replaces with an
  equal copy (`vary-meta`). They're read 25 at a
  time ("Load more"), keyed by end of period rather than an offset, which
  Datomic can't apply before sorting; `reconciliations/split-page` leaves the
  last date of a full page for the next one so none on that date are
  skipped. It asks for `omit-items=true`: a reconciliation is otherwise read
  with all of its transaction items (`after-read`, or SQL's `post-select`),
  which made each page hundreds of KB (issue #346). The `:omit-items?` select
  option skips them. Each row links to `views/reconciliations/show.cljs`, and
  an unfinished one also to `/accounts/:id/reconcile`; a statement upload
  sits under the table. It requires `accountant`, which can't be loaded by
  the client tests, so the accounts views link to it rather than navigate
- `views/reconciliations/show.cljs` - `/reconciliations/:id` (issue #345,
  a regex route; see the transactions page). Read-only: the account, end of
  period, balance, status, statement and the items covered, with a Continue
  button for an unfinished one. `GET /api/reconciliations/:id` reads the
  reconciliation with `omit-items?` and then its items with
  `:select-also` the transaction's description and date, earliest first
- `views/bottom_nav.cljs` - the tab bar fixed to the bottom of screens below
  `lg` (issue #308): Add (the Receipts page), Accounts, Reports, Search, and
  More, a bottom sheet with the rest of the nav items under their group
  headings. Badges show on the
  slots and in the sheet. The navbar's logo goes to the dashboard. `core/current-page`
  renders it with the same decorated nav items as the navbar, which then
  hides its hamburger, once there's a user and an entity; the page root gets
  `with-bottom-nav` so the content clears the bar. A route sets
  `:active-nav` to the id of its slot or nav item to highlight it
- `nav.cljc` - organizes the nav items (issue #310). `core/authenticated-nav-items`
  stays a flat list (the bottom nav and the command palette use it as is), but
  an item can name a `:group` (`:activity` - receipts, reconciliations, review,
  scheduled; `:setup` - commodities, imports, entities, users).
  `navbar-items` turns each group into a dropdown, with its members' badges
  totalled on the toggle, and drops Search, which the desktop navbar shows as
  an icon that opens the command palette (`command-palette/open`); `sections`
  gives the More sheet its headings. Entity switching stays in the offcanvas
  opened by the entity name
- `views/command_palette.cljs` - pressing `/` outside a field opens a single
  combobox (issue #309) that offers the matching UI actions; ↑/↓, Enter and
  Esc drive it. `core/current-page` renders it alongside the bottom nav.
  The commands and the matcher are in `commands.cljc` (pure, so tested on
  both sides): `nav-commands` from the decorated nav items,
  `account-commands` (view transactions, edit) from `state/accounts`, and
  `search`, which ranks a prefix of the label or a keyword over a later
  word's start over a substring, and always ends with a transaction search
  for the input. Account commands go to `/accounts/:id` and
  `/accounts/:id/edit`, regex routes like `/accounts/:id/reconcile` that
  pass the accounts page `index` the id and an action

## Command-Line Sign In (`cli_logins.clj`)

The command-line app (`money login`, dgknght/money-cli) signs in through the
browser with a device-code flow, as in clj-groceries (issue #22). See the
`clj-money.cli-logins` docstring for the steps.
- `api/cli_logins.clj` - `POST /api/cli-logins` and `POST
  /api/cli-logins/token` take no authentication, because the CLI has none
  yet: they're in a separate `api/` route group in `web/handler.clj` without
  `:authentication` (the CLI sends everything under `/api`). The token
  endpoint takes `deviceCode` (JSON) or `:device-code` (edn) and answers 400
  with `{"error": ...}` (`authorization_pending`, `expired_token`,
  `invalid_grant`) until it can answer 200 with `authToken`. JSON keys are
  camelCase by the API's convention. `POST
  /api/cli-logins/:user-code/approve` is authenticated
- A `cli-login` entity (`:device-code`, `:user-code`, `:user`, `:expires-at`)
  lives for 10 minutes; it's removed when its token is issued or it's found
  expired, and starting a login removes expired ones. It has no
  authorization rules, because it's never served as a resource. SQL reads
  `:expires-at` as a local date-time, so `db/sql/cli_logins.clj` turns it
  back into an instant
- `views/cli_logins.cljs` - `/cli/login?code=...`, the approval page. It's
  not a public path, so a signed-out user is sent to sign in first
- `return_path.cljs` - when the app sends a user to `/login` (a non-public
  path while signed out, or a 401 in `api/end-session`), it remembers the
  path in session storage, and goes back there once they sign in: from the
  password form, or on the page load that follows an OAuth sign-in
  (`core/dispatch-or-return`)

## Integrant System

`clj-money.system` defines the server's components (storage, the change
publisher and propagation subscription, the budget monitor cache, image storage,
progress tracker factory, external service config, web handler and web
server) as an Integrant system. Storage-like components reach the code
through dynamic vars bound per request, by `system/with-components` and by the
test harness. The service config is passed explicitly: request handlers get
it with `clj-money.web.system/component`. See the "Integrant System" wiki page (https://git.dgknght.com/dgknght/clj-money/wiki/Integrant-System).

## Price Providers (`prices/`)

`clj-money.prices/Provider` fetches the price of a commodity for a date
(`(fetch provider commodity {:date d})`, nil when there's none). The
`::prices/provider` component is built from `:prices` by the
`prices/provider` multimethod, and request handlers get it with
`(clj-money.web.system/component req :prices)`. Providers are composed in the
config: a decorator's method builds the provider under its `:inner` key and
wraps it.
- `::alpha-vantage/provider`, `::eodhd/provider` call the external APIs.
  Both quote `:currency` commodities (crypto) in USD: Alpha Vantage with
  `DIGITAL_CURRENCY_DAILY`, eodhd with the `<SYM>-USD.CC` ticker. The fetch
  API never asks for the price of the entity's default commodity
- `::redis/cache` caches fetched prices by symbol and date. `:bypass-cache?
  true` in the fetch options ignores the cached price and replaces it with a
  fresh one (the API's `bypass-cache=true` param, the "Bypass cache" checkbox
  in the Prices card)
- `::fallback/provider` tries each of its `:providers` in order and returns
  the first price found. A provider that throws is treated as having no
  price, so the next one is tried; nil when none has a price. The fallback
  logs only a one-line warning; wrap each provider in `::observable/provider`
  for the stack trace and error metrics
- `::observable/provider` logs and traces each fetch (`prices/fetch` span) and
  records `clj_money.prices.fetch.duration`, attributed to the inner provider
  and exchange, with an outcome of `found`, `not_found` or `error` (plus
  `error.type`). The provider is identified by the observable's `:name` (e.g.
  `"alpha-vantage"`), or by the inner `::prices/provider` key when it's
  omitted, in the metric and span attributes and as a `[name]` prefix on its
  log entries. Put it inside the cache so only external calls are measured,
  and wrap each provider separately to tell them apart
- Tests use `clj-money.prices.mock/mock` (test config) or pass their own
  provider to `test-handler/build-app` as `:prices`

## Propagation (publish/subscribe)

Changes to one entity often affect others (a transaction changes account
balances, a price changes account values, a lot or its lot items change a
commodity's shares owned). This follows the publish/subscribe pattern used in clj-groceries:

- `entities/put-many` and `entities/delete-many` publish a `[before after]`
  change tuple for each changed entity to the `::entities/publisher`
  component, bound per request as `entities/*publisher*` (or passed with the
  `:publisher` option; `nil` publishes nothing). When no publisher is bound
  (CLI tasks, the REPL, imports), nothing is published.
- The `::prop/subscription` component (`entities/propagation.clj`) subscribes
  to every entity type that implements the `prop/propagate` multimethod and
  propagates the changes **asynchronously**, one at a time, in publish order,
  on a background thread. `propagate` returns the entities to put; those puts
  are not themselves published. After handling each change (even when it
  fails), it signals `::prop/propagated` with the change under
  `::prop/change`, for subscribers that depend on the propagated state.
- The publisher taps a single `core.async` mult rather than using `pub`, so
  that a subscriber sees messages in publish order across topics.
- Because propagation is asynchronous, a transaction can be propagated before
  an earlier transaction in the same account has been. Re-indexing takes its
  basis from the last *indexed* item, and propagating the earlier
  transaction re-indexes everything after it.
- Imports and test contexts bind `*publisher*` to nil and run
  `prop/propagate-all` once at the end instead.
- The subscription exports metrics: `clj_money.propagation.duration` and
  `clj_money.propagation.lag` (publish to propagated; `publish*` stamps
  each message with `::entities/published-at` metadata) histograms, tagged
  with `entity.type` and, on failure, `error.type`; and the
  `clj_money.propagation.queue.size` gauge, tagged with `queue`
  (`publisher` or `subscription`). Each channel buffers 1000 messages and
  core.async throws on `put!` once 1024 more are pending, so a publisher
  queue size approaching ~2000 means requests are about to fail.

In tests, `with-test-storage` (used by `dbtest` and `reset-db`) starts a
publisher and subscription for each test. Use `put-and-propagate`,
`delete-and-propagate`, `propagated` or `await-propagation` from
`clj-money.test-helpers` before asserting on propagated state. The test web
handler (`web/test_handler.clj`) waits for propagation after each request.

## Budget Monitor Cache (`monitor_cache.clj`)

The dashboard's budget monitors (`reports.monitor/report`) are slow to
compute, so `GET /api/entities/:entity-id/reports/budget-monitors` gets them
through the `::monitor-cache/cache` component (`monitor-cache/fetch`; with
no cache, as in the REPL and most tests, they're computed every time).
Monitors are cached by account and as-of date, and evicted on a background
thread:

- for a transaction, on its `::prop/propagated` signal, not on the change
  itself, because monitors are computed from propagated balances. Only the
  monitors whose account or descendants (`reports.monitor/account-ids`)
  appear on its items, before or after the change, are evicted.
- for any budget, budget item or account change, all monitors.
- after `:ttl-minutes` (config `:monitor-cache`, default 60), for changes
  that aren't published (imports, the REPL).

Every eviction advances a generation counter, and a monitor computed while
the generation changed isn't stored. Use `monitor-cache/await-evictions` in
tests before asserting on a cached monitor.

## Lots (`lots.clj`)

A lot stores only its account, commodity and purchase date. Its
`:lot/shares-purchased`, `:lot/shares-owned` and `:lot/purchase-price` are
derived from its lot items (`:buy` and `:receive` add shares, `:sell` and
`:transfer` remove them).

- Read lots with `clj-money.lots/select` (`:open? true` for lots that still
  have shares) to get the derived values. `entities/select` and
  `entities/find` return lots without them.
- The derived values can't be used in criteria, and are dropped when a lot is
  saved.
- A sale changes a lot's shares without changing the lot, so a commodity's
  shares owned is also propagated from the lot items of a transaction, and
  from lot items that are saved directly (by a split).
- The old attributes and columns still exist, but are retired and out of date.

## Reports (`reports.clj`, `reports/`)

Each report lives in its own child namespace of `clj-money.reports`
(`balance-sheet`, `income-statement`, `budget`, `monitor`, `portfolio`,
`lots`, `commodities-account-summary`), and each exposes a `report`
function. Code shared by more than one report, such as
`valuate-accounts` and `summarize-account-type`, stays in
`clj-money.reports`.

The portfolio report is the exception to the server building the rows of a
report. `reports.portfolio/report` returns the valued accounts with their
lots, and the client turns them into rows with
`reports.portfolio-aggregation/aggregate` (cljc), so switching between by
account and by commodity doesn't fetch anything. The API returns the rows
instead when it's given `aggregate` (`by-account` or `by-commodity`), which
money-cli (`../money-cli`) depends on.

## Report Cache (`report_cache.clj`)

The balance sheet, income statement, and budget reports are fetched through
the `::report-cache/cache` component (`report-cache/balance-sheet`,
`income-statement`, `budget`; with no cache they're computed every time).
It works like the monitor cache, with the same generation counter, TTL
(config `:report-cache`, default 60 minutes) and `await-evictions`. Each
report is cached by its entity or budget and dates, and covers a range of
transaction dates (a balance sheet: up to its as-of date; an income
statement: since to as-of; a budget report: the budget's start date to its
as-of date, or end date when none is given). Reports are evicted:

- for a transaction, on its `::prop/propagated` signal, only the reports of
  its entity whose range includes its transaction date, before or after the
  change.
- for a propagated price, lot or lot item change, all reports.
- for any account, budget, budget item or entity change, all reports.

## Dual-Storage Model

SQL and Datomic are both supported simultaneously. Tests run against both via
the `dbtest` macro, which iterates over all configured strategies. API tests
use the `reset-db` fixture and run against the active strategy only. Both
reuse one Integrant-managed storage instance per test database (see the
"Testing" wiki page, https://git.dgknght.com/dgknght/clj-money/wiki/Testing).

## Entity Attribute Naming

All entity attributes use namespaced keywords: `:account/name`,
`:transaction/date`. This convention is consistent across SQL and Datomic.

## 4-Layer Entity Pattern

Each entity type has implementations across four layers:

| Layer | File | Responsibilities |
|-------|------|-----------------|
| Spec | `entities/<entity>s.clj` | `clojure.spec` definitions, business rules |
| SQL | `db/sql/<entity>s.clj` | `entity-keys`, `before-save`, `after-read` |
| Datomic | `db/datomic/<entity>s.clj` | `deconstruct`, `after-read` |
| Auth | `authorization/<entity>s.clj` | `allowed?`, `scope` |
| API | `api/<entity>s.clj` + `.cljs` | server handlers, ClojureScript client |

### Querying entities

`entities/select`, `count`, `find-by`, `find` and `find-many` take their
options as keyword arguments. When the entity type can't be inferred from
the criteria's attribute namespaces (e.g. `{}`, `{:id ...}`, or criteria
that mix namespaces), pass it with `:entity-type` rather than wrapping the
criteria with `util/entity-type`:

```clojure
(entities/select {:transaction-item/quantity 12.34M}
                 :entity-type :transaction
                 :sort [:transaction/transaction-date])
```

A non-literal options map can still be passed as the last argument (Clojure
1.11+ accepts a trailing map for keyword arguments).

## Central Entity Registry (`entities/schema.cljc`)

Defines every entity type with its fields, refs, and primary keys.
Drives `attributes`, `reference-attributes`, `relationships`, and `prune`
functions used throughout the codebase.

## Authorization Flow

`entities/auth_helpers.clj` defines the `fetch-entity` multimethod, which
resolves authorization chains — e.g. attachment → transaction → entity → user.
`owner-or-granted?` performs the final ownership/grant check.

`allowed?` gets namespaced actions (`::authorization/show`), but a grant's
permissions hold plain ones (`:show`, see `grants/actions`).
`user-granted-access?` maps one to the other; `::destroy` becomes `:delete`
and `::recalculate` becomes `:update`. An action missing from that map is
never granted. Resource types that aren't in `grants/resource-types` take
the permissions of the type they belong to (`grant-resource-types`, e.g. a
lot or trade takes `:account`'s, and a transaction item or scheduled
transaction takes `:transaction`'s).

`scope` takes an action. With `::authorization/index`, the default for
`+scope`, it limits a query to the entities the user owns, plus those the
user holds an `:index` grant on for the resource type. Lists use this.
With `::authorization/manage`, any permission on the type will do. Use it
for a lookup by id that goes on to `authorize`, which then checks the action
itself. Never pass `::manage` to a lookup that skips `authorize`. Each
`scope` method calls `auth-helpers/entity-scope` with the attribute that
reaches the entity, e.g. `:transaction/entity` for an attachment, which
joins through the transaction. A user without any entities gets the old
owner-only criteria, because SQL can't query `IN ()`.

`authorize` throws `::authorization/not-found` when the user can't see the
resource, and `::authorization/forbidden` when the user can see it but not
take the action. `middleware/handle-exception` returns 404 and 403 for these.

Multi-hop chains call `fetch-entity` recursively. Add a dispatch for any new
entity that requires `owner-or-granted?`.

Reports aren't stored, so `api/reports.clj` authorizes a pseudo-resource,
`{:report/entity entity}`, with `::authorization/show`
(`authorization/reports.clj`). It looks up the entity, or the budget for
the budget report, without `+scope`. Otherwise a grantee would need an
`:entity` or `:budget` grant to reach a report. Running a report takes the
`:report` permission alone. Don't tag the pseudo-resource with
`util/entity-type`, which only accepts stored types. Its type comes from
the `:report` key namespace.

## `bounding-where-clause` (db/datomic.clj)

Needs a case for every entity type. Add one when creating a new entity.

## ref.clj Files

Each storage layer has a `ref.clj` that requires all entity-specific namespaces
to trigger multimethod registration:
- `entities/ref.clj`
- `db/sql/ref.clj`
- `db/datomic/ref.clj`

## Test Infrastructure (`test/clj_money/test_context.clj`)

Provides:
- `find-<entity>` helper functions for locating test records
- `prepare` multimethod for seeding entity data
- `basic-context` fixture used across test namespaces

## Receipt Ingestion (`ingestion/`)

A photo of a receipt is read by a vision model and turned into a transaction.
- `ingestion.clj` - the `ReceiptReader`, `StatementReader`,
  `TransactionCategorizer` (see Bank Imports) and `Closeable`
  protocols, and the `receipt-reader` and `statement-reader` multimethods,
  which build a provider's reader from config (`:ingestion` in
  `env/dev/config.edn`). `ingestion/reader.clj` defines a component for each,
  `::ing/receipt-reader` and `::ing/statement-reader` (the handler's
  `:receipt-reader` and `:statement-reader`), both given the same config: one
  reader for every kind of document, or, when the config has `:receipts` or
  `:statements`, a separate reader for that kind (e.g., Gemini for receipts
  and a local Ollama model for the more sensitive statements). A reader under
  one of those keys takes nothing from the rest of the config. Readers are
  composed in the config: a decorator is a provider too, whose method builds
  the reader under its `:reader` and wraps it. `::otel-ing/observable`
  (`otel/ingestion.clj`, receipts and statements) traces and measures calls,
  attributed to the innermost reader's provider and model, in an
  `ingestion/read-receipt` (or `-statement`) span; `::pdf/pdf`
  (statements only) is described below. Unwrapped readers aren't measured.
  The span carries `clj_money.ingestion.id` from the `:ingestion-id` read
  option (the receipt-ingestion API passes it) and what the decorated
  reader is given (`clj_money.ingestion.content.*`: `mime_type`, `size`,
  `width`/`height` via `transform/dimensions`, or `text_length` for text
  already read; a stream is left unread). The Gemini reader adds what only
  it knows, via `otel/current-span` (issue #435): `gen_ai.request.model`
  and `clj_money.ingestion.timeout_ms` (defaults included), the `attempts`
  and last `http.response.status_code`, `gen_ai.response.finish_reasons`,
  and for an error response Gemini's
  `clj_money.ingestion.error.status`/`.message`
  `ingestion/ref.clj` requires every provider's namespace so the methods load
- Ollama models are given a receipt's contents rather than the image, by one
  of two receipt decorators (issue #208): `::ocr/ocr` (`ingestion/ocr.clj`)
  runs the `tesseract` command (installed in the Dockerfile; `:command`,
  `:language` and `:psm` are configurable) with Sauvola thresholding, killing
  it after `:timeout-ms` (60000, for each image; issue #221, via
  `clj-money.shell/sh`, which is `clojure.java.shell/sh` with a timeout),
  first
  enlarging an image smaller than `:min-image-dimension` (3000, via
  `scale/enlarge`), and gives `{:text ...}`, read
  much faster by a text model (`qwen3:8b` by default); a PDF's own text is
  used when it has some. `ocr` returns nil when no text is read, Tesseract
  times out, the slip's `= Total:` line has no amount OCR could read (a
  handwritten total, issue #220; the model isn't called), or the total the
  model read isn't among the amounts in the text (e.g., a
  handwritten total OCR misread), so configure it as the first of the
  `:alternatives` of a `::logic/or` reader (`ingestion/logic.clj`, issue
  #222), followed by `scale` → `base64`, so the slow vision model only reads
  what OCR can't. `::logic/or` reads the receipt into memory and tries each
  alternative in turn, returning the first non-nil result (and throwing if
  there's none); its `:reader` (e.g., `ollama`) is created once and put
  under the `:reader` of each alternative's innermost decorator.
  `::base64/base64` (`ingestion/base64.clj`) gives
  `{:images [base64 ...]}`, for the `:vision-model`, encoding the image as it
  is; configure it under `::scale/scale` (`ingestion/scale.clj`, which holds
  `shrink`, `:max-image-dimension` 1280 by default) to send the image
  scaled down. `ollama.clj` knows nothing of images beyond sending the
  base64 it's given, and refuses a receipt or PDF itself. Configure
  `::orient/orient` (`ingestion/orient.clj`) outside either, to turn a
  phone photo upright as its EXIF orientation tag says (read from the JPEG
  header by hand, without an EXIF library); neither Tesseract nor `ImageIO`
  applies the tag, so a sideways photo reads as nothing.
  The decorators deal in bytes, strings and maps; the Java interop is kept
  in wrapper namespaces (issue #278), as `clj-money.mime` keeps it for
  email: `clj-money.images.transform` (EXIF `orientation`, `upright`,
  `rescale`, with ImageIO and Java 2D), `clj-money.pdf` (`read-text`,
  `page-images`, with PDFBox, and `render-html`, with openhtmltopdf), `clj-money.content-type` (`sniff`, by the
  leading bytes) and `clj-money.base64` (`encode`). Each decorator reads
  its source with `clj-money.io/read-bytes`.
  `ollama/receipt-defaults` holds the models
- Receipts can be uploaded as emails (`.eml`, issue #180).
  `::email/email` (`ingestion/email.clj`) is configured outermost. The
  Jakarta Mail (`org.eclipse.angus/angus-mail`) and jsoup interop is kept
  in `clj-money.mime`, which reads a message into plain data (`parse`,
  `message?`, `html->text`, `inline-images`, `text->html`). It recognizes an
  email by its leading header field and passes anything else on unchanged.
  An email's first image or PDF attachment goes down the chain like an
  uploaded photo. A part with a Content-ID (`:embedded?` from `mime/parse`)
  is skipped: it's an image the HTML body displays, like a logo, even when
  the sender marks it as an attachment. Without one, its subject, sender
  and text body (the plain part, or the HTML part turned into lines with
  jsoup) are passed on as
  `{:text ... :origin :email}`. Every receipt decorator (`orient`, `logic/or`,
  `ocr`, `scale`, `base64`) passes a map (contents already read) on
  unchanged; `ocr` skips its total-in-text check for it. Ollama introduces
  the text as an email by `:origin`, and Gemini sends `{:text}` as a text
  part. The schema's required `is_receipt` lets the model say an email
  isn't a receipt
- `ingestion/ollama.clj` - the Ollama provider. `request-body` and `post-request`
  are public so the evaluation harness sends exactly what the app sends
- `ingestion/receipts.clj` - the prompt, the JSON schema (`account-options`
  looks up the entity's accounts; `schema` takes those options, and each
  reader passes the `:account-options` it's given), and
  `make-trx`, which builds the transaction from the model's answer. Whatever
  the items don't cover (tax the model didn't attribute to items, a tip) is
  spread across them in proportion to their amounts, so the transaction
  balances. Amounts are parsed from the model's JSON as decimals. An account
  the model didn't choose, or that doesn't exist, is replaced with the first
  of its choices (payment methods by name, expense accounts by path) for the
  user to correct; with no payment methods set up, the read fails
- `ingestion/evaluation.clj` - a harness that scores models, with and without
  the GPU, against receipts with hand-written expected answers
  (`lein eval-receipts -- --help`). It calls a live Ollama server, so it is
  not part of the test suite and is excluded from coverage; its scoring
  functions are unit tested

Reading a receipt is slow, so it runs in the background, tracked by a
`receipt-ingestion` entity (`:status` is `:pending`, `:processing`,
`:complete`, `:failed` or `:rejected`). When the model's `:is-receipt` is
false, the read fails with `:failure-reason :not-a-receipt` and no
transaction is created; the client shows that as information rather than an
error. When the image's content isn't in image storage, it fails with
`:failure-reason :image-missing`. Any other failure has no reason.
- `api/receipt_ingestions.clj` - `POST /api/entities/:entity-id/receipt-ingestions`
  takes the image (multipart, `image`), creates the receipt-ingestion and
  reads the receipt in a `future` with the `:receipt-reader` component,
  through `ingestion/receipt_processing.clj` (`process`), passing its id as
  `:ingestion-id`. When
  complete, `:receipt-ingestion/receipt` holds the result in the receipt
  form's `:receipt/...` shape (accounts as refs), stored as edn.
  `GET /api/receipt-ingestions/:id` is polled by the client
- A successful read also creates the transaction, with
  `:transaction/source :ingestion` and `:transaction/review-status :pending`,
  referenced by `:receipt-ingestion/transaction`, and attaches the receipt
  image to it (caption "Receipt"). For an uploaded email, each image or PDF
  attached to it (`email/attachments`, which leaves out embedded parts) is
  stored as an image of its own and attached too, captioned with its
  filename, so it can be viewed without opening the `.eml`. An email with
  none attached (the receipt is its body) gets a PDF of its body instead
  (`email/body-pdf`, caption "Email", issue #279): the HTML part, with
  `cid:` images swapped for data URIs from the email's own parts
  (`mime/inline-images`, by `:content-id`), or the plain part in a `<pre>`,
  rendered by `pdf/render-html` (openhtmltopdf, CSS 2.1 only). Its URI
  resolver and resource access control refuse everything but data URIs, so
  no tracking pixel or other remote resource is fetched (and no request is
  sent for an uploaded email, SSRF). A body that can't be rendered is
  logged and skipped. The raw HTML is never attached: the attachment viewer
  opens a blob URL with the app's origin, where a script could read the
  auth token. A transaction
  without a source was created by the user; it has no review status, or
  `:accepted`.
  The user accepts by updating the transaction's review status, and rejects
  with `PATCH /api/receipt-ingestions/:id` (`:status :rejected` and a required
  `:rejection-reason`), which deletes the transaction
- `api/receipt_ingestions.cljs` - the client functions
- `views/receipts.cljs` - choosing an image with the Scan button, or an
  `.eml` with the Email button (no receipt image is shown for it), uploads it
  and polls until it's read, then opens the transaction in the form. Until
  then (`:reading?` in the page state), the form is replaced by placeholders
  and a spinner, and the receipt image replaces the recent transactions. While
  the form is unchanged, the buttons are Accept (saves with review status
  `:accepted`) and Reject (asks for a reason). Any edit restores Enter and
  Cancel, and saving still accepts it. Until it's accepted or rejected, the image
  input stays hidden and the receipt image stays up
- `views/ingestion_settings.cljs` - the off-canvas drawer, opened by the gear
  joined to the Scan button, for the entity settings the reader uses:
  `:settings/payment-methods` and `:settings/expense-accounts` (sets of
  account refs; Datomic retracts removed ones in `deconstruct`) and
  `:settings/expense-hints` (edited one per line)
- Pending review queue: transactions with `:transaction/review-status
  :pending`, from receipts and statements, are listed on the Review page
  (`views/review.cljs`, `/review`). `GET /api/entities/:entity-id/transactions`
  filters by `review-status`, and `.../transactions/count` returns
  `{:count n}`. `GET /api/entities/:entity-id/receipt-ingestions?transaction-id=...`
  (repeatable, required) finds the ingestions that created the listed
  transactions, to label each row's source. Every row links to the
  transaction page (`views.transactions.page/path`, see UI Elements), shown
  from its asset or liability account, where saving it accepts it. For one
  read from a receipt, that page shows the receipt image beside the form and
  offers Reject (with a reason, via the ingestion, which deletes the
  transaction)
- Mailboxes (issue #180): an entity's receipts can be emailed to a mailbox
  the app checks over IMAPS.
  - `mailbox` entity (one per entity, unique `entity_id`): host, port,
    username, password, folders (edn; a label is read by its folder, issue
    #484), allowed senders (edn, an optional filter on top of the folders),
    `folder-states` (edn map of folder name to `{:uid-validity :last-uid}`,
    since UIDs only mean something within one folder), `checked-at` and
    `error`. Saving drops the state of a folder no longer listed.
    `after-read` turns a mailbox Datomic still holds from before #484
    (`:mailbox/folder`, `uid-validity`, `last-uid`) into one with a list of
    one folder and no poll state. The password is
    encrypted with `clj-money.crypto` (AES-GCM) using
    `:mailbox-encryption-key` from the config (in `services/config`);
    `api/mailboxes.clj` encrypts it on save (a blank one keeps the saved
    one) and never returns it. Only the entity's owner can manage it: no
    grant type covers it. Changing the host or username forgets every
    folder's state.
  - `ingestion/mail.clj`: `MailClient` (`imap-client` in production, stubbed
    in `mail_test.clj`; each call names the folder) and `check-mailbox`, which checks
    each folder in turn. A folder's first check reads its unread messages;
    later ones read UIDs after its `last-uid` (or unread ones again if its
    UIDVALIDITY changed). A folder that fails keeps its state and doesn't
    stop the others; the errors are joined into `error`, prefixed with the
    folder when there's more than one. A message from a sender not allowed is
    left alone; a Message-ID already on a receipt-ingestion is only marked
    read; others are saved as a `message/rfc822` image and read through
    `ingestion/receipt_processing.clj` (`process`, shared with uploads), then
    marked read. `receipt-ingestion/message-id` is unique per entity in SQL.
  - `::ing/mail-poller` component: a scheduled executor, off unless
    `:mail-poller {:enabled? true :interval-minutes n}` is configured
    (`:session-properties` adds Jakarta Mail session properties to the
    IMAPS connections). It binds the storage, publisher and image storage
    itself, as it runs outside a request.
  - `mail_imap_test.clj` runs `imap-client` against an in-memory GreenMail
    IMAPS server (a test-profile dependency), trusting its self-signed
    certificate through the session properties.
  - `views/ingestion_settings.cljs` has the Mailbox section of the receipt
    settings drawer (`api/mailboxes.cljs`), with the last check's time or
    error
- `pending_review.cljs` - `load-count` sets `state/pending-review-count`,
  shown as the badge on the Review nav item. It's loaded by
  `app/watch-entity` when the entity changes, by `app/receive-entities` when
  the fetched entity has the id restored from the cookie (page load, where
  the watch sees no change), and after a pending transaction is accepted,
  rejected or reconciled. Kept out of `app.cljs` because namespaces loaded by
  the client tests can't require `accountant` (it touches `window` at load)

## Statement Ingestion (`ingestion/statements.clj`)

A PDF of a bank or credit card statement is read by the model and turned into
an unfinished (`:new`) reconciliation of the account (issue #182).
- `StatementReader/read-statement` - Gemini reads the PDF itself, and allows a
  statement more output tokens than a receipt. Ollama models can't read a PDF,
  so its config is wrapped in a `::pdf/pdf` reader (`ingestion/pdf.clj`,
  over `clj-money.pdf`; neither knows of the other), which gives it the PDF's contents in place of the PDF: `{:text ...}`, sent
  with the prompt to a text model (`qwen3:8b` by default), or, for a PDF with
  too little text to have been anything but scanned, `{:page-images [...]}`
  (PNG bytes). `::scale/scale` and `::base64/base64` also decorate statement
  readers, scaling the page images and turning them into the
  `{:images [base64 ...]}` the Ollama reader sends to the `:vision-model`;
  both pass `{:text ...}` on as it is. So the Ollama chain for statements is
  `pdf` → `scale` (`:max-image-dimension 1600`) → `image` → `ollama`.
  `ollama/statement-defaults` holds the larger context and output limits a
  statement needs
- `ingestion/statements.clj`:
  - `account-options`: the asset and liability paths the account is chosen
    from (left out when the user gave the account; commodity accounts are
    never offered), and the leaf paths of every non-equity account for the
    other side of each line. `:symbols` (the entity's non-currency commodity
    symbols) is added when the account is a trading account, or when it's
    unknown and the entity has one; it's what turns on the investment parts
    of the `schema` and `prompt`
  - `schema` and `prompt`: each line's `amount` is **signed by its effect on
    the account balance**, so a deposit to checking and a charge on a credit
    card are both positive. This matches `:transaction-item/polarized-quantity`
  - `candidate-items`: the account's items from 7 days before the period
    through its end that aren't in a completed reconciliation
  - `match-items`: a pure function pairing each line with an item of the same
    polarized amount within 7 days. The nearest date wins, then the most
    similar description (`ingestion/text.clj`). Each item is used once
  - `make-trx`: a `:source :ingestion`, `:review-status :pending` transaction
    for each unmatched line. The model's category is used, or the first income
    (money in) or expense (money out) account (`other-account`)
  - `make-reconciliation`: the matched and new items, the statement's closing
    date and balance. Adds to the account's reconciliation in progress, if any
- `api/statement_ingestions.clj` - `POST /api/entities/:entity-id/statement-ingestions`
  (multipart `statement`, optional `account-id`) and `GET
  /api/statement-ingestions/:id`, like receipts. It reads the statement in a
  `future` with the `:statement-reader` component. `PATCH
  /api/statement-ingestions/:id` corrects a `:failed` or `:conflict`
  ingestion whose statement was read (422 otherwise): it merges the
  `:period-start`, `:period-end`, `:opening-balance` and `:closing-balance`
  given in `:statement-ingestion/statement` into the stored statement (blank
  ones keep what the model read), optionally sets
  `:statement-ingestion/account`, and runs `reconcile-statement` again in a
  `future`, without the model, replacing the reconciliation in progress if
  `:statement-ingestion/replace?` is true
- `ingestion/statement_reconciliation.clj` - `reconcile` reads the statement
  and saves it on the ingestion, then `reconcile-statement` does the rest,
  so that a statement that can't be reconciled keeps what the model read, for
  the user to correct (`views/statement_upload.cljs` shows it in a form in
  place of the reading indicator, all of whose fields are required; on the
  reconciliation form, it fills the form's end of period and balance
  instead, and Try Again validates and sends those):
  resolves the account, matches the lines, creates the
  transactions and saves the reconciliation (or, for a trading account, the
  reconciliations; see below). The `statement-ingestion` entity
  holds the model's raw answer and any `:warnings` (e.g., the opening balance
  doesn't match the last reconciliation), both as edn. A statement ending on
  or before the last completed reconciliation fails before anything is saved.
  So does one whose account has a reconciliation in progress with a different
  end of period or balance, with status `:conflict`, until the user confirms
  that it should be replaced (`replace?`). Replacing removes the items from
  the reconciliations in progress first, before any transaction is created:
  propagating a new transaction re-puts the later items in the account as
  they were read, which put back an item removed from the reconciliation in
  the meantime;
  if the reconciliation can't be saved, the new transactions are deleted
  with `trading/delete-transaction`, which undoes a trade (restoring its
  lots), latest first. The statement is attached to the new transactions only
  once everything else is saved: the background propagation of an
  attachment re-puts its transaction's `:transaction/attachment-count`, which
  in Datomic resurrected a transaction deleted by the rollback
- The reconciliation refers to the statement's image
  (`:reconciliation/statement`), set by the read or attached by hand from the
  reconciliation form (uploaded with `POST /api/images`). The ref is safe for
  the join planner because the path from reconciliation to user through the
  image is longer than the one through the account. The account page's
  Reconciliations button lists them, latest first, with each statement
- An image is shared with an entity by what refers to it, an attachment or a
  reconciliation's statement (`authorization/images.clj`), and a grant's
  permission for that kind of thing covers the image. `web/images.clj` finds
  the image by id and leaves the decision to the authorization
- The statement-ingestion refers to its account but **not** to the
  reconciliation: the ref would give stowaway's join planner a second path
  from reconciliation to entity, as short as the one through the account, and
  scoped reconciliation queries took it and came back empty. Find the
  reconciliation as the account's `:new` one
- Completing a reconciliation (`api/reconciliations.clj`) accepts its pending
  transactions; saving one from the transaction form accepts it too
- Only items in a **completed** reconciliation are locked
  (`entities.transactions/reconciled-items-for-trx`): their quantities and
  actions can't change, they can move only to the reconciled account or one
  of its descendants (`include-children?` isn't saved, so the
  reconciliation's account stands in for it), and their transaction can't be
  deleted
  (`IllegalStateException`, returned as a 400 by `DELETE
  /api/transactions/:id`). Items in a reconciliation in progress can be
  edited or deleted. The register loads the account's open reconciliation
  ids (`:open-reconciliation-ids`) to show those items with a dash rather
  than a check, and disables Delete on completed ones
- `views/statement_upload.cljs` - the file input and poll loop, shared by
  `views/reconciliations/page.cljs` (the `/reconciliations` page, whose
  upload navigates to `/accounts/:id/reconcile` to open the account's
  reconciliation) and the "Read from a statement" input on the
  reconciliation form
- Test fixtures (`fixtures/statements/`) are fictitious statements
  with the expected model answers; real statements must not be committed
- API tests pass their own reader to `web.test-handler/build-app`

### Investment statements (`ingestion/investment_statements.clj`)

A brokerage or retirement account statement reconciles a trading account
(issue #211). The trading account holds the cash, in currency, and each
commodity account beneath it holds shares, so they can't share one balance:
- With `:symbols` in the account options, each line also has a `type`
  (`cash`, `buy`, `sell` or `reinvest`), and a trade has its `symbol` and
  `shares` (always positive; `normalize` takes the absolute value). The
  statement has `holdings`, the shares of each commodity at the end of the
  period. The opening and closing balances are of the cash only. A reinvested
  dividend is one `reinvest` line whose `amount` is the dividend. The
  settlement (sweep) fund, e.g. Vanguard's Federal Money Market Fund, is the
  cash: the prompt says to leave out sweeps in and out of it, and to list its
  dividend as a `cash` line without the reinvestment
- `resolve-lines` finds each trade's commodity by symbol; a trade in a
  commodity the entity doesn't have is dropped, with a warning. Because the
  model doesn't always follow the prompt, it first drops a `cash` line dated
  the same as a reinvestment for the opposite amount (the purchase listed
  anyway), and treats a `reinvest` line without a symbol as the settlement
  fund's dividend, a `cash` line
- `match-lines`: a trade matches an item in its commodity account with the
  same change in shares within 7 days (`match-items` with `:match?`). Each
  matched trade's cash movement, dated as it was recorded, is then matched to
  the trading account's items (two for a reinvestment: the dividend in and
  the purchase out). Items have no reference to their transaction in
  Datomic, so they can't be paired that way. The cash lines are matched to
  the cash items left
- Unmatched trades are recorded with `trading/buy` (a reinvestment with
  `:trade/dividend?` and the model's category as the dividend account) or
  `trading/sell`, with `:trade/transaction-attributes` marking their
  transactions `:source :ingestion`, `:review-status :pending`. Unmatched
  cash lines use `make-trx`
- `make-reconciliations`: one `:new` reconciliation for the trading
  account's cash, with the closing balance, and one for each commodity
  account with items on the statement or shares in the holdings, with the
  shares held (zero if not in the holdings). Holdings of a commodity with no
  account under the trading account produce a warning. A commodity account
  with a completed reconciliation on or after the statement's end is left
  as it is, with a warning, rather than failing the statement

## Bank Files (`bank_files.clj`)

`clj-money.bank-files/parse` reads the transactions in a bank download
(issue #482): OFX 1.x (SGML) and 2.x (XML), which covers QFX and QBO, or
CSV. The format comes from the content (`format-of`), not the file name,
since banks sometimes send a different format than the one asked for; a
QIF file is refused. Each transaction is `{:transaction-date :amount
:description}`, plus `:fit-id` (OFX `FITID`) from OFX. The amount is
positive for money into the account and negative for money out, for a bank
account and a credit card alike. `:date-basis :posted` posts on the date the
bank posted it rather than the transaction date (OFX `DTUSER`, or the CSV's
transaction date column), falling back to whichever the file has.
`:invert?` reverses the signs. CSV columns are found by their usual names
(Chase, Capital One) unless named with `:columns`; a file has a signed
amount column, or a debit (money out) and a credit (money in) column. A
file that can't be read throws an ex-info with `::bank-files/error
::bank-files/invalid`, naming the CSV row (counted from the header).

## Bank Imports (`bank_imports.clj`)

`clj-money.bank-imports/plan` works out what importing the parsed
transactions into an account would do, giving each a `:status`: `:new`
(with the other side's `:account`, and the step that chose it in
`:categorized-by`), `:duplicate` (with the existing `:transaction`) or
`:uncategorized`. Transactions with no amount are left out. `make-trx`
builds the transaction to post for a `:new` one: money into the account
debits it, for an asset and a liability alike, `:transaction/source` is
`:bank-import`, and the account's item keeps the bank's ID in
`:transaction-item/fit-id`.

The other account comes from the first of these steps that places the
transaction. Only `:rule` is trusted: the others are guesses, posted
pending review (`:transaction/review-status :pending`, which only an
`:ingestion` or `:bank-import` transaction may have), so they land in the
Review queue.
1. `:rule` (with `:rule`): payee rules are the entity setting
   `:settings/payee-rules`, an ordered vector of
   `#:payee-rule{:pattern :account}`. The first pattern that matches the
   whole description wins; `*` matches any text and `?` one character, in
   any case (as in money-cli's `--rules`). They're stored as data, not refs
   (a JSON array in SQL, an edn string in Datomic), so `before-save` keeps
   only each account's id, the spec checks that the accounts belong to the
   entity, and `plan` ignores a rule whose account no longer exists or is
   the account being imported into
2. `:history` (with the `:precedent` transaction): the other account of the
   account's transaction, over the past year, whose description is most like
   the row's (`ingestion.text/similarity`, leaving out words with digits,
   such as store numbers; at least 0.5), latest first among equals. It must
   have two items and not be pending review, so earlier guesses aren't built
   on
3. `:model`: the `:categorizer` option, a `TransactionCategorizer`
   (`ingestion.clj`, `categorize-transactions`), is sent the rows still
   unplaced, 100 at a time, each with its index in the plan. The prompt and
   schema are in `ingestion/transactions.clj`; the choices are the statement
   categories (`statements/account-options`) and the expense hints apply.
   Ollama (`qwen3:8b`, text only), Gemini and `::otel-ing/observable`
   implement it. A suggestion that isn't an account, or is the account
   itself, is ignored; if the model fails, the step is skipped with a
   warning. The `::ing/transaction-categorizer` component is configured
   like the readers, under `:ingestion :transactions` (or the shared
   config). It's optional: with no provider for it, it's nil (as in
   production until a `:transactions` reader is configured). The handler
   gets it as `:transaction-categorizer`
4. `:fallback`: the `:fallback-account`, if given. Otherwise the row is
   `:uncategorized` and isn't posted
- Duplicates: a row matches an item in the account with the same FITID,
  within 7 days of the row's date. Otherwise, a row and an item that can't
  be told apart by FITID (one of them has none) match on date, amount and
  description (trimmed, any case). Each item matches one row at most
- `process` and `post` drive a `bank-import` entity (`:account`, `:status` -
  `:pending`, `:processing`, `:ready`, `:posted` or `:failed` - the `:plan`
  as edn, and `:error`). Its entity is its account's: it's scoped and
  authorized through `:account/entity`, as a lot is, and deleted with its
  account (Datomic's `propagate-delete :account`). `process` plans the import and saves
  the plan, `:ready`. `post` applies the user's changes (`{:index i
  :account ref}` places a new or uncategorized row as `:categorized-by
  :user`, which isn't pending review; `{:index i :skip? true}` skips a new
  one, `:skipped`), then saves each new row's transaction, marking the row
  `:posted` with its `:transaction`. A transaction that can't be saved
  leaves the import `:failed` with the rows posted so far, and posting
  again posts the rest. Another import of the same file, planned before
  this one was posted, doesn't see its transactions, so posting both
  imports them twice
- `api/bank_imports.clj` (and `.cljs`):
  - `POST /api/accounts/:account-id/bank-imports` (multipart `file`; optional
    `fallback-account-id`, `date-basis` (`posted`), `invert`, and CSV
    columns as `transaction-date-column`, `posted-date-column`,
    `description-column`, `amount-column`, `debit-column` and
    `credit-column`) parses the file right away, answering 422 with
    `{:message ...}` when it can't be read, then creates the import and
    plans it in a `future` with the `:transaction-categorizer` component.
    The client polls `GET /api/bank-imports/:id`
  - `POST /api/bank-imports/:id/post` with `{:changes [...]}` posts it (422
    when it isn't ready, a change can't be applied, or a change's account
    isn't the entity's). `DELETE /api/bank-imports/:id` discards it
  - A grant's `:transaction` permissions cover bank imports
    (`grant-resource-types`), as importing creates transactions
- `views/bank_imports.cljs` - the import page, `/accounts/:id/import`
  (`import-path`), linked as "Import" from the account register. It uploads
  the file with the options (fallback account, posted dates, reversed
  signs, and, for a CSV file, the columns, chosen from its header, read in
  the browser), polls until the plan is ready, and shows it: the account of
  a new or uncategorized row can be changed and a new row skipped, then
  "Post" sends them as changes. A failed post shows the error and "Post the
  Rest". A drawer edits the entity's `:settings/payee-rules`, in order,
  saved through the entities API. `bank_import_plan.cljs` holds the pure
  parts: the starting edits, the changes they're posted as, and reading a
  CSV header
