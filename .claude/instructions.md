# Clojure Code Style Guidelines for clj-money

## General Clojure Conventions

### Naming
- Use kebab-case for functions, variables, and namespaces
- Prefix predicates with `?` (e.g., `valid?`, `empty?`)
- Use `->` prefix for conversion/transformation functions (e.g., `->attribute-key`)
- Use descriptive names that convey intent
- Do not use more words than necessary to convey intent within the current context

### Code Organization
- Keep namespaces focused and cohesive
- Use `require` with aliases for external dependencies
- Import Java classes explicitly in `:import` declarations
- Prefer pure functions where possible
- Resolve any warnings presented by clj-kondo

### Error Handling
- Use meaningful error messages
- Prefer explicit error handling over silent failures

## Project-Specific Conventions

### OpenTelemetry/Observability
- Use the `clj-money.otel/with-tracing` macro for custom spans
- Use `clj-money.otel/set-attribute` for adding span attributes
- Attribute keys should follow snake_case convention (handled by helper)
- Keep span names descriptive and operation-focused
- Instrument a component by decorating its protocol rather than adding
  tracing to each implementation (see `clj-money.db/tracing-storage`,
  `clj-money.otel.ingestion/observable-reader` and
  `clj-money.prices.observable/provider`)
- `with-tracing` can't wrap the body of a core.async `go` block (it puts
  the body in a fn, which `go` can't park across), and the span context is
  thread-local, so it doesn't follow work onto other threads. Run blocking
  work on `a/thread` and trace it there (see `clj-money.import/run-import`)
- Use `clj-money.otel/histogram` and `clj-money.otel/record` for metrics.
  Follow OpenTelemetry semantic convention names where one exists (e.g.
  `gen_ai.client.operation.duration`); a duration histogram already counts
  calls, so a separate counter isn't needed. Failures are recorded in the
  same histogram with an `error.type` attribute rather than a separate
  counter
- Pass `:buckets otel/duration-buckets` to duration histograms in seconds;
  the SDK's default buckets are sized for milliseconds
- Use `clj-money.otel/gauge` for values sampled at collection time (e.g.
  queue sizes) and close it with `otel/close-gauge` when the owning
  component halts
- The reader component (`clj-money.ingestion.reader`) wraps every reader
  in `observable-reader`, so implementations stay free of observability
  code. A reader reports token usage by attaching `:clj-money.ingestion/usage`
  metadata
  (`:model`, `:input-tokens`, `:output-tokens`) to its result, and,
  optionally, `:input-type` (`"text"` or `"image"`) and `:durations`, the
  server's timings in seconds (`:total`, `:load`, `:prompt-eval`, `:eval`),
  which the ollama reader reports and the decorator records in the
  `clj_money.ingestion.model.<phase>.duration` histograms
- The browser client is traced by the OpenTelemetry JS SDK, bundled by
  esbuild from `src/js/otel.js` into `resources/js/otel-bundle.js` on
  `npm install` and loaded as a foreign lib (`src/deps.cljs`).
  `clj-money.otel` (cljs) starts it when the server passes
  `:otel-endpoint` (config `:otel-browser-endpoint`) in the app config.
  Anything ClojureScript reads from the bundle must be declared in
  `src/otel-externs.js`, or advanced compilation renames it
- To test telemetry, require `clj-money.otel-helpers` (test), which
  installs an in-memory OpenTelemetry SDK as the global instance, and call
  `capture` with a function: it returns the `:result` (or `:exception`)
  along with the `:spans` and `:metrics` produced during the call.
  `collect-metrics` collects metrics (e.g. gauges) outside of `capture`.
  Spans are only recorded during `capture`. Histograms are bound to the
  global instance when first used, so a test that asserts on one must load
  the helper before it is used (e.g. create the histogram in the test)

### Charts
- Charts (e.g. the Account History report) are drawn by Chart.js, bundled
  by esbuild from `src/js/chart.js` into `resources/js/chart-bundle.js` on
  `npm install` like the OpenTelemetry bundle above (externs in
  `src/chart-externs.js`). `clj-money.chart/chart` is a Reagent component
  that takes a Chart.js configuration as a Clojure map
- The ClojureScript compiler memoizes what it reads from `src/deps.cljs`
  for the life of the JVM, so after adding a foreign lib restart the JVM
  running figwheel (restarting figwheel within the same REPL isn't enough)
  and run `lein clean` so nothing compiled without the lib is reused (see
  `.claude/troubleshooting.md`)
- The cljsjs externs can lag behind the library: `src/react-dom-externs.js`
  adds the `ReactDOM` functions they leave out (e.g. `flushSync`, which
  `reagent.dom.client` uses). Dev builds don't rename properties, so a
  missing extern only breaks the advanced (`fig:prod`) build; after using a
  new function from a cljsjs library, build with `lein fig:prod` and check
  that its name survives in `resources/public/cljs-out/clj-money.js`

### Testing
- Use `clojure.test` framework
- Test files mirror source structure with `_test` suffix
- Write focused unit tests with clear assertions

### Dependencies
- Keep dependency exclusions explicit and documented when needed
- Prefer stable, well-maintained libraries

## Development Workflow

### REPL Development
- Use `lein clean` if encountering stale compilation issues
- Reload namespaces with `:reload` flag when making changes
- Remember that macro changes require reloading both the defining namespace and consuming namespaces

### Environment Configuration
- Use environment variables for runtime configuration (OpenTelemetry, database, etc.)
- Keep sensitive data out of source control
- Document required environment variables
