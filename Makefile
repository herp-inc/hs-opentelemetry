.PHONY: all
all: all.cabal-9.6

.PHONY: all.cabal-9.6
all.cabal-9.6:
	cabal v2-build --jobs --enable-tests --enable-benchmarks all
	cabal v2-test --jobs all

.PHONY: build.all
build.all: build.all.cabal-9.6

.PHONY: build.all.cabal-9.6
build.all.cabal-9.6:
	cabal build --jobs --enable-tests --enable-benchmarks all

# format requires fourmolu 0.13.1.0 or later
.PHONY: format
format:
	fourmolu --mode inplace $$(git ls-files '*.hs' ':!:otlp/' ':!:semantic-conventions/src/OpenTelemetry/SemanticConventions.hs')

.PHONY: format.check
format.check:
	fourmolu --mode check $$(git ls-files '*.hs' ':!:otlp/' ':!:semantic-conventions/src/OpenTelemetry/SemanticConventions.hs')

CABALS := \
  api/hs-opentelemetry-api.cabal\
  examples/hspec/hspec-example.cabal\
  examples/otlp-demo/otlp-demo.cabal\
  examples/yesod-minimal/yesod-minimal.cabal\
  exporters/handle/hs-opentelemetry-exporter-handle.cabal\
  exporters/in-memory/hs-opentelemetry-exporter-in-memory.cabal\
  exporters/otlp/hs-opentelemetry-exporter-otlp.cabal\
  exporters/prometheus/hs-opentelemetry-exporter-prometheus.cabal\
  instrumentation/amazonka/hs-opentelemetry-instrumentation-amazonka.cabal\
  instrumentation/cloudflare/hs-opentelemetry-instrumentation-cloudflare.cabal\
  instrumentation/conduit/hs-opentelemetry-instrumentation-conduit.cabal\
  instrumentation/gogol/hs-opentelemetry-instrumentation-gogol.cabal\
  instrumentation/hspec/hs-opentelemetry-instrumentation-hspec.cabal\
  instrumentation/http-client/hs-opentelemetry-instrumentation-http-client.cabal\
  instrumentation/persistent/hs-opentelemetry-instrumentation-persistent.cabal\
  instrumentation/postgresql-simple/hs-opentelemetry-instrumentation-postgresql-simple.cabal\
  instrumentation/wai/hs-opentelemetry-instrumentation-wai.cabal\
  instrumentation/yesod/hs-opentelemetry-instrumentation-yesod.cabal\
  otlp/hs-opentelemetry-otlp.cabal\
  propagators/b3/hs-opentelemetry-propagator-b3.cabal\
  propagators/w3c/hs-opentelemetry-propagator-w3c.cabal\
  sdk/hs-opentelemetry-sdk.cabal\
  utils/exceptions/hs-opentelemetry-utils-exceptions.cabal\
  vendors/honeycomb/hs-opentelemetry-vendor-honeycomb.cabal

.PHONY: hpack
hpack: $(CABALS)

api/hs-opentelemetry-api.cabal: api/package.yaml FORCE
	(cd api; hpack)

examples/hspec/hspec-example.cabal: examples/hspec/package.yaml FORCE
	(cd examples/hspec; hpack)

examples/otlp-demo/otlp-demo.cabal: examples/otlp-demo/package.yaml FORCE
	(cd examples/otlp-demo; hpack)

examples/yesod-minimal/yesod-minimal.cabal: examples/yesod-minimal/package.yaml FORCE
	(cd examples/yesod-minimal; hpack)

exporters/handle/hs-opentelemetry-exporter-handle.cabal: exporters/handle/package.yaml FORCE
	(cd exporters/handle; hpack)

exporters/in-memory/hs-opentelemetry-exporter-in-memory.cabal: exporters/in-memory/package.yaml FORCE
	(cd exporters/in-memory; hpack)

exporters/otlp/hs-opentelemetry-exporter-otlp.cabal: exporters/otlp/package.yaml FORCE
	(cd exporters/otlp; hpack)

exporters/prometheus/hs-opentelemetry-exporter-prometheus.cabal: exporters/prometheus/package.yaml FORCE
	(cd exporters/prometheus; hpack)

instrumentation/amazonka/hs-opentelemetry-instrumentation-amazonka.cabal: instrumentation/amazonka/package.yaml FORCE
	(cd instrumentation/amazonka; hpack)

instrumentation/cloudflare/hs-opentelemetry-instrumentation-cloudflare.cabal: instrumentation/cloudflare/package.yaml FORCE
	(cd instrumentation/cloudflare; hpack)

instrumentation/conduit/hs-opentelemetry-instrumentation-conduit.cabal: instrumentation/conduit/package.yaml FORCE
	(cd instrumentation/conduit; hpack)

instrumentation/gogol/hs-opentelemetry-instrumentation-gogol.cabal: instrumentation/gogol/package.yaml FORCE
	(cd instrumentation/gogol; hpack)

instrumentation/hspec/hs-opentelemetry-instrumentation-hspec.cabal: instrumentation/hspec/package.yaml FORCE
	(cd instrumentation/hspec; hpack)

instrumentation/http-client/hs-opentelemetry-instrumentation-http-client.cabal: instrumentation/http-client/package.yaml FORCE
	(cd instrumentation/http-client; hpack)

instrumentation/persistent/hs-opentelemetry-instrumentation-persistent.cabal: instrumentation/persistent/package.yaml FORCE
	(cd instrumentation/persistent; hpack)

instrumentation/postgresql-simple/hs-opentelemetry-instrumentation-postgresql-simple.cabal: instrumentation/postgresql-simple/package.yaml FORCE
	(cd instrumentation/postgresql-simple; hpack)

instrumentation/wai/hs-opentelemetry-instrumentation-wai.cabal: instrumentation/wai/package.yaml FORCE
	(cd instrumentation/wai; hpack)

instrumentation/yesod/hs-opentelemetry-instrumentation-yesod.cabal: instrumentation/yesod/package.yaml FORCE
	(cd instrumentation/yesod; hpack)

otlp/hs-opentelemetry-otlp.cabal: otlp/package.yaml FORCE
	(cd otlp; hpack)

propagators/b3/hs-opentelemetry-propagator-b3.cabal: propagators/b3/package.yaml FORCE
	(cd propagators/b3; hpack)

propagators/w3c/hs-opentelemetry-propagator-w3c.cabal: propagators/w3c/package.yaml FORCE
	(cd propagators/w3c; hpack)

sdk/hs-opentelemetry-sdk.cabal: sdk/package.yaml FORCE
	(cd sdk; hpack)

utils/exceptions/hs-opentelemetry-utils-exceptions.cabal: utils/exceptions/package.yaml FORCE
	(cd utils/exceptions; hpack)

vendors/honeycomb/hs-opentelemetry-vendor-honeycomb.cabal: vendors/honeycomb/package.yaml FORCE
	(cd vendors/honeycomb; hpack)

# ── Benchmark regression detection ──────────────────────────────────────
# Save a baseline on your machine, then check after changes.
# Baselines are machine-specific and stored in benchmarks/.

.PHONY: bench.save
bench.save:
	scripts/bench-regression save

.PHONY: bench.check
bench.check:
	scripts/bench-regression check

# Strict mode: 10% threshold (use for focused perf work)
.PHONY: bench.check.strict
bench.check.strict:
	scripts/bench-regression check 10

.PHONY: bench.compare
bench.compare:
	scripts/bench-regression compare

.PHONY: bench.normalize
bench.normalize:
	scripts/bench-regression normalize

# Hack https://www.gnu.org/software/make/manual/html_node/Force-Targets.html
FORCE:
