{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
-- an option for Template Haskell
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

import qualified Data.Map as M
import Data.Text (Text, pack)
import Network.Wai.Handler.Warp (run)
import OpenTelemetry.Configuration.Create (OTelSignals (otelMeterProvider, otelTracerProvider))
import OpenTelemetry.Instrumentation.Wai (newOpenTelemetryWaiMiddleware')
import OpenTelemetry.Instrumentation.Yesod (
  RouteRenderer (RouteRenderer),
  YesodOpenTelemetryTrace (getTracerProvider),
  getSiteTracer,
  mkRouteToPatternWithSubsites,
  mkRouteToRendererWithSubsites,
  openTelemetryYesodMiddleware,
 )
import OpenTelemetry.Metric.Core (getMeter)
import OpenTelemetry.SDK (withOpenTelemetry)
import OpenTelemetry.Trace (TracerProvider)
import OpenTelemetry.Trace.Monad (MonadTracer (getTracer))
import Subsite (Subsite (Subsite))
import qualified Subsite
import Yesod.Core (
  HandlerFor,
  RenderRoute (renderRoute),
  Yesod (errorHandler, yesodMiddleware),
  defaultYesodMiddleware,
  mkYesod,
  parseRoutes,
  toWaiApp,
 )
import Yesod.Core.Handler (provideRep, selectRep)
import Yesod.Routes.TH.Types (ResourceTree)


-- | This is my data type. There are many like it, but this one is mine.
data Site = Site
  { tracerProvider :: TracerProvider
  , subsite :: Subsite
  }


$( do
     let routes :: [ResourceTree String]
         routes =
           [parseRoutes|
          / RootR GET
          /subsite SubsiteR Subsite subsite
        |]
     concat
       <$> sequence
         [ mkRouteToRendererWithSubsites ''Site (M.fromList [("Subsite", [|Subsite.routeToRenderer|])]) routes
         , mkRouteToPatternWithSubsites ''Site (M.fromList [("Subsite", [|Subsite.routeToPattern|])]) routes
         , mkYesod "Site" routes
         ]
 )


instance Yesod Site where
  yesodMiddleware m = openTelemetryYesodMiddleware (RouteRenderer routeToRenderer routeToPattern) $ defaultYesodMiddleware m
  errorHandler err = selectRep $ provideRep $ pure $ pack $ show err


instance YesodOpenTelemetryTrace Site where
  getTracerProvider = tracerProvider


instance MonadTracer (HandlerFor Site) where
  getTracer = getSiteTracer


getRootR :: Handler Text
getRootR = pure "GET /"


main :: IO ()
main =
  withOpenTelemetry $ \otel -> do
    let tp = otelTracerProvider otel
    meter <- getMeter (otelMeterProvider otel) "yesod-subsite"
    waiApp <- toWaiApp $ Site tp Subsite
    openTelemetryWaiMiddleware <- newOpenTelemetryWaiMiddleware' tp meter
    run 3000 $ openTelemetryWaiMiddleware waiApp
