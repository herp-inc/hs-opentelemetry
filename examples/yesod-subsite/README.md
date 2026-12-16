# yesod-subsite Example

This example shows how to use hs-opentelemetry-instrumentation-wai and hs-opentelemetry-instrumentation-yesod with Yesod subsite.

Requests to routes inside the subsite are recorded with the routes inside the subsite, e.g. `http.route` of `/subsite/foo` is `/subsite/foo` and `http.handler` of it is `SubsiteR.FooR`.

## How to Run

Run a following command to start Jaeger.

```
$ docker run --rm -p 4318:4318 -p 16686:16686 jaegertracing/all-in-one
```

Build and run this example in another shell.

```
$ OTEL_SERVICE_NAME=yesod-subsite cabal run yesod-subsite
```

You can access following end points.

- http://localhost:16686/
  - Jaeger UI
- http://localhost:3000/
  - target app
- http://localhost:3000/subsite
  - target app (subsite)
- http://localhost:3000/subsite/foo
  - target app (subsite)

When you access the target app, OpenTelemetry's traces are sent to the Jaeger.
And you can see the traces at http://localhost:16686.
