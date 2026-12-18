{-# LANGUAGE OverloadedStrings #-}

import Control.Exception (bracket)
import Control.Monad (void)
import Data.Text (Text)
import Herp.Logger hiding ((.=))
import OpenTelemetry.Attributes (unkey)
import OpenTelemetry.Instrumentation.Herp.Logger.Datadog
import OpenTelemetry.Resource
import OpenTelemetry.Trace
import OpenTelemetry.Vendor.Datadog


main :: IO ()
main = do
  let
    resource :: Resource
    resource =
      mkResource
        [ unkey envKey .= ("test" :: Text)
        , unkey serviceKey .= ("hs-opentelemetry" :: Text)
        , unkey versionKey .= ("0" :: Text)
        ]
  bracket
    ( do
        (processors, options) <- getTracerProviderInitializationOptions' resource
        createTracerProvider processors options
    )
    (\tracerProvider -> void $ shutdownTracerProvider tracerProvider Nothing)
    $ \tracerProvider ->
      let loggerConfig = appendHooksToConfig tracerProvider defaultLoggerConfig
      in do
           withLogger loggerConfig $ \logger -> do
             let tracer = makeTracer tracerProvider "main" tracerOptions
             inSpan' tracer "main" defaultSpanArguments $ \span -> do
               addAttribute span (unkey envKey) ("test" :: Text)
               logIO logger "log"
