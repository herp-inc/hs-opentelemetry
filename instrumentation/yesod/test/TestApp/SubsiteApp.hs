{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE ViewPatterns #-}

-- | A site with subsites, which traces with its own tracer provider.
module TestApp.SubsiteApp (
  SubsiteApp (..),
  Route (..),
  SubsiteUserR (..),
  routeToRenderer,
  routeToPattern,
) where

import qualified Data.HashMap.Strict as H
import qualified Data.Map as M
import OpenTelemetry.Instrumentation.Yesod
import OpenTelemetry.Trace.Core (TracerProvider, addAttributes, toAttribute)
import OpenTelemetry.Trace.Monad (MonadTracer (..))
import TestApp.ApiSub (ApiSub (..))
import qualified TestApp.ApiSub as ApiSub
import Yesod.Core


newtype SubsiteApp = SubsiteApp {subsiteAppTracerProvider :: TracerProvider}


getApiSub :: SubsiteApp -> ApiSub
getApiSub _ = ApiSub


getApiSubWithId :: SubsiteApp -> Int -> ApiSub
getApiSubWithId _ _ = ApiSub


mkYesodData
  "SubsiteApp"
  [parseRoutes|
/ SubsiteHomeR GET
/api SubsiteApiR ApiSub getApiSub
/orgs/#Int SubsiteOrgApiR ApiSub getApiSubWithId
/users/#Int SubsiteUserR:
  /api SubsiteUserApiR ApiSub getApiSubWithId
|]


mkRouteToRendererWithSubsites
  ''SubsiteApp
  (M.fromList [("ApiSub", [|ApiSub.routeToRenderer|])])
  [parseRoutes|
/ SubsiteHomeR GET
/api SubsiteApiR ApiSub getApiSub
/orgs/#Int SubsiteOrgApiR ApiSub getApiSubWithId
/users/#Int SubsiteUserR:
  /api SubsiteUserApiR ApiSub getApiSubWithId
|]


mkRouteToPatternWithSubsites
  ''SubsiteApp
  (M.fromList [("ApiSub", [|ApiSub.routeToPattern|])])
  [parseRoutes|
/ SubsiteHomeR GET
/api SubsiteApiR ApiSub getApiSub
/orgs/#Int SubsiteOrgApiR ApiSub getApiSubWithId
/users/#Int SubsiteUserR:
  /api SubsiteUserApiR ApiSub getApiSubWithId
|]


instance YesodOpenTelemetryTrace SubsiteApp where
  getTracerProvider = subsiteAppTracerProvider


instance MonadTracer (HandlerFor SubsiteApp) where
  getTracer = getSiteTracer


instance Yesod SubsiteApp where
  yesodMiddleware =
    openTelemetryYesodMiddleware
      RouteRenderer
        { nameRender = routeToRenderer
        , pathRender = routeToPattern
        }


getSubsiteHomeR :: HandlerFor SubsiteApp Html
getSubsiteHomeR = do
  mspan <- getHandlerSpan
  mapM_ (\s -> addAttributes s $ H.singleton "test.handler_span" (toAttribute True)) mspan
  return ""


mkYesodDispatch
  "SubsiteApp"
  [parseRoutes|
/ SubsiteHomeR GET
/api SubsiteApiR ApiSub getApiSub
/orgs/#Int SubsiteOrgApiR ApiSub getApiSubWithId
/users/#Int SubsiteUserR:
  /api SubsiteUserApiR ApiSub getApiSubWithId
|]
