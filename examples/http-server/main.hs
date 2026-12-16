{-# LANGUAGE OverloadedStrings #-}

import Control.Exception (bracket)
import Control.Monad (void)
import qualified Network.HTTP.Client as H
import qualified Network.HTTP.Types.Status as H
import qualified Network.Wai as W
import qualified Network.Wai.Handler.Warp as W
import OpenTelemetry.Instrumentation.HttpClient (httpClientInstrumentationConfig, newTracedManager)
import OpenTelemetry.Instrumentation.Wai (newOpenTelemetryWaiMiddleware)
import OpenTelemetry.Propagator (setGlobalTextMapPropagator)
import OpenTelemetry.Propagator.Datadog (datadogTraceContextPropagator)
import OpenTelemetry.Trace (
  initializeGlobalTracerProvider,
  shutdownTracerProvider,
 )
import System.Environment (getArgs)


main :: IO ()
main = do
  args <- getArgs
  bracket
    initializeGlobalTracerProvider
    (\tracerProvider -> void $ shutdownTracerProvider tracerProvider Nothing)
    $ \_ -> do
      case args of
        ["datadog"] -> setGlobalTextMapPropagator datadogTraceContextPropagator
        _ -> pure ()
      httpClient <- newTracedManager httpClientInstrumentationConfig H.defaultManagerSettings
      tracerMiddleware <- newOpenTelemetryWaiMiddleware
      W.run 7777 $ tracerMiddleware $ app httpClient


app :: H.Manager -> W.Application
app httpManager req res =
  case W.pathInfo req of
    ["1"] -> do
      newReq <- H.parseRequest "http://localhost:7777/2"
      newRes <- H.httpLbs newReq httpManager
      res $ W.responseLBS H.ok200 [] $ "1 (" <> H.responseBody newRes <> ")"
    ["2"] -> res $ W.responseLBS H.ok200 [] "2"
    _ -> res $ W.responseLBS H.ok200 [] "other"
