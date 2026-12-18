{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternGuards #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -fno-warn-orphans -Wno-simplifiable-class-constraints #-}

{- |
Module      : OpenTelemetry.Instrumentation.Yesod
Copyright   : (c) Ian Duncan, 2021-2026
License     : BSD-3
Description : Automatic tracing for Yesod web applications
Stability   : experimental

= Overview

Provides Yesod middleware that automatically creates spans for incoming
HTTP requests. Uses Yesod's type-safe routing to produce meaningful span
names (e.g. \"GET UserR\" instead of \"GET /users/123\").

= Quick example

@
import OpenTelemetry.Instrumentation.Yesod (openTelemetryYesodMiddleware)

instance Yesod App where
  yesodMiddleware = openTelemetryYesodMiddleware . defaultYesodMiddleware
@

= What gets traced

* A @Server@ span per request, named after the Yesod route type
* Standard HTTP attributes: method, status code, path, scheme
* Trace context extracted from incoming request headers

= Subsites

'mkRouteToRenderer' and 'mkRouteToPattern' render a route into a subsite as
the subsite route itself (e.g. @ApiR@ and @\/api\/**@). To render routes
inside the subsite, generate @routeToRenderer@ and @routeToPattern@ for the
subsite as well, and pass them to 'mkRouteToRendererWithSubsites' and
'mkRouteToPatternWithSubsites' keyed by the subsite type name:

@
-- In the module of the subsite
mkRouteToRenderer ''ApiSub resourcesApiSub
mkRouteToPattern ''ApiSub resourcesApiSub

-- In the module of the master site
import qualified ApiSub

mkRouteToRendererWithSubsites ''App (Map.fromList [(\"ApiSub\", [|ApiSub.routeToRenderer|])]) resourcesApp
mkRouteToPatternWithSubsites ''App (Map.fromList [(\"ApiSub\", [|ApiSub.routeToPattern|])]) resourcesApp
@

Then @ApiR (ApiSubItemR 7)@ is rendered as @ApiR.ApiSubItemR@ and
@\/api\/item\/#{Int}@.

= Tracer provider per site

By default, spans are created with the global tracer provider. To use a
tracer provider held by the site instead, implement 'YesodOpenTelemetryTrace'
and override 'MonadTracer' for the handler of the site:

@
data App = App { appTracerProvider :: TracerProvider }

instance YesodOpenTelemetryTrace App where
  getTracerProvider = appTracerProvider

instance MonadTracer (HandlerFor App) where
  getTracer = getSiteTracer
@

[HTTP semantic conventions migration:](https://opentelemetry.io/blog/2023/http-conventions-declared-stable/#migration-plan)
set @OTEL_SEMCONV_STABILITY_OPT_IN@ to @http@, @http/dup@, or leave unset for legacy-only.
-}
module OpenTelemetry.Instrumentation.Yesod (
  -- * Middleware functionality
  openTelemetryYesodMiddleware,
  RouteRenderer (..),
  mkRouteToRenderer,
  mkRouteToPattern,
  getHandlerSpan,

  -- ** Subsites
  mkRouteToRendererWithSubsites,
  mkRouteToPatternWithSubsites,

  -- * Tracer provider per site
  YesodOpenTelemetryTrace (..),
  getSiteTracer,

  -- * Utilities
  rheSiteL,
  handlerEnvL,

  -- * Testing helpers
  renderPattern,
  exceptionTypeName,
  shouldMarkException,
  isInternalError,
) where

import Control.Monad (when)
import qualified Data.HashMap.Strict as H
import Data.List (intercalate)
import Data.Map (Map)
import qualified Data.Map as M
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Typeable (typeOf)
import qualified Data.Vault.Lazy as V
import Language.Haskell.TH
import Lens.Micro
import Network.Wai (requestHeaders, requestMethod, vault)
import OpenTelemetry.Attributes.Key (AttributeKey (..), unkey)
import qualified OpenTelemetry.Context as Context
import OpenTelemetry.Instrumentation.Wai (requestContext)
import qualified OpenTelemetry.SemanticConventions as SC
import OpenTelemetry.SemanticsConfig
import OpenTelemetry.Trace.Core hiding (inSpan, inSpan', inSpan'')
import OpenTelemetry.Trace.Monad
import System.IO.Unsafe (unsafePerformIO)
import UnliftIO.Exception
import Yesod.Core
import Yesod.Core.Types
import Yesod.Routes.TH.Types


handlerEnvL :: Lens' (HandlerData child site) (RunHandlerEnv child site)
handlerEnvL = lens handlerEnv (\h e -> h {handlerEnv = e})
{-# INLINE handlerEnvL #-}


rheSiteL :: Lens' (RunHandlerEnv child site) site
rheSiteL = lens rheSite (\rhe new -> rhe {rheSite = new})
{-# INLINE rheSiteL #-}


-- | Uses the global tracer provider. Define a more specific instance to override it, e.g. with 'getSiteTracer'.
instance {-# OVERLAPPABLE #-} MonadTracer (HandlerFor site) where
  getTracer = do
    tp <- getGlobalTracerProvider
    pure $ makeTracer tp $detectInstrumentationLibrary tracerOptions


-- | A site that holds the 'TracerProvider' to trace its handlers with.
class YesodOpenTelemetryTrace site where
  getTracerProvider :: site -> TracerProvider


{- | A 'Tracer' made from the 'TracerProvider' of the site.

Use this to implement 'MonadTracer' for the handler of the site:

@
instance MonadTracer (HandlerFor App) where
  getTracer = getSiteTracer
@
-}
getSiteTracer :: (MonadHandler m, YesodOpenTelemetryTrace (HandlerSite m)) => m Tracer
getSiteTracer = do
  site <- getYesod
  pure $ makeTracer (getTracerProvider site) $detectInstrumentationLibrary tracerOptions


{- | Template Haskell to generate a function named routeToRendererFunction.

 For a route like HomeR, this function returns "HomeR".

 For routes with parents, this function returns e.g. "FooR.BarR.BazR".

 For routes into subsites, this function returns e.g. "ApiR". Use
 'mkRouteToRendererWithSubsites' to render routes inside subsites.
-}
mkRouteToRenderer :: Name -> [ResourceTree a] -> Q [Dec]
mkRouteToRenderer appName = mkRouteToRendererWith appName (const Nothing)


{- | Like 'mkRouteToRenderer', but renders routes inside subsites with the
 given @routeToRenderer@ expressions of the subsites, keyed by subsite type
 names, e.g. "ApiR.ApiSubItemR".

 Routes into subsites not in the map are rendered as 'mkRouteToRenderer' does.
-}
mkRouteToRendererWithSubsites
  :: Name
  -- ^ Yesod site type
  -> Map String ExpQ
  -- ^ @routeToRenderer@ expressions of subsites, keyed by subsite type names
  -> [ResourceTree String]
  -> Q [Dec]
mkRouteToRendererWithSubsites appName subsites = mkRouteToRendererWith appName (`M.lookup` subsites)


mkRouteToRendererWith :: Name -> (a -> Maybe ExpQ) -> [ResourceTree a] -> Q [Dec]
mkRouteToRendererWith appName lookupSubsite ress = do
  let fnName = mkName "routeToRenderer"
  sequence
    [ sigD fnName [t|Route $(conT appName) -> Text|]
    , funD fnName $ concatMap (goTree lookupSubsite id []) ress
    ]


goTree :: (a -> Maybe ExpQ) -> (Q Pat -> Q Pat) -> [String] -> ResourceTree a -> [Q Clause]
goTree lookupSubsite front names (ResourceLeaf res) = [goRes lookupSubsite front names res]
goTree lookupSubsite front names (ResourceParent name _check pieces trees) =
  concatMap (goTree lookupSubsite front' (names <> [name])) trees
  where
    front' = front . conP (mkName name) . (replicate (countDynamic pieces) wildP <>) . pure


goRes :: (a -> Maybe ExpQ) -> (Q Pat -> Q Pat) -> [String] -> Resource a -> Q Clause
goRes lookupSubsite front names Resource {resourceName, resourcePieces, resourceDispatch} =
  case resourceDispatch of
    Subsite {subsiteType}
      | Just subRenderer <- lookupSubsite subsiteType -> do
          subRoute <- newName "subRoute"
          clause
            [front $ conP (mkName resourceName) $ replicate (countDynamic resourcePieces) wildP <> [varP subRoute]]
            (normalB [|T.pack prefix <> $subRenderer $(varE subRoute)|])
            []
    _ ->
      clause
        [front $ recP (mkName resourceName) []]
        (normalB [|T.pack rendered|])
        []
  where
    rendered = intercalate "." (names <> [resourceName])
    prefix = rendered <> "."


{- | Template Haskell to generate a function named routeToPattern.

 For routes into subsites, this function returns e.g. "/api/**". Use
 'mkRouteToPatternWithSubsites' to render routes inside subsites.
-}
mkRouteToPattern :: Name -> [ResourceTree String] -> Q [Dec]
mkRouteToPattern appName = mkRouteToPatternWithSubsites appName M.empty


{- | Like 'mkRouteToPattern', but renders routes inside subsites with the
 given @routeToPattern@ expressions of the subsites, keyed by subsite type
 names, e.g. "/api/item/#{Int}".

 Routes into subsites not in the map are rendered as 'mkRouteToPattern' does.
-}
mkRouteToPatternWithSubsites
  :: Name
  -- ^ Yesod site type
  -> Map String ExpQ
  -- ^ @routeToPattern@ expressions of subsites, keyed by subsite type names
  -> [ResourceTree String]
  -> Q [Dec]
mkRouteToPatternWithSubsites appName subsites ress = do
  let fnName = mkName "routeToPattern"
  sequence
    [ sigD fnName [t|Route $(conT appName) -> Text|]
    , funD fnName $ mkClause <$> flatten ress
    ]
  where
    parentPieceWrapper (parentName, pieces) nestedPat =
      conP (mkName parentName) $ replicate (countDynamic pieces) wildP <> [nestedPat]
    mkClause fr@FlatResource {frParentPieces, frName, frPieces, frDispatch} =
      case frDispatch of
        Subsite {subsiteType}
          | Just subPattern <- M.lookup subsiteType subsites -> do
              subRoute <- newName "subRoute"
              let base = renderSubsitePatternBase fr
                  subPath = [|$subPattern $(varE subRoute)|]
                  body
                    | null (patternPieces fr) = [|T.pack base <> $subPath|]
                    | otherwise =
                        [|
                          let p = $subPath
                          in if p == T.pack "/" then T.pack base else T.pack base <> p
                          |]
              clause
                [ foldr parentPieceWrapper (conP (mkName frName) $ replicate (countDynamic frPieces) wildP <> [varP subRoute]) frParentPieces
                ]
                (normalB body)
                []
        _ -> do
          let pat = renderPattern fr
          clause
            [foldr parentPieceWrapper (recP (mkName frName) []) frParentPieces]
            (normalB [|T.pack pat|])
            []


countDynamic :: [Piece a] -> Int
countDynamic = length . filter isDynamic
  where
    isDynamic Dynamic {} = True
    isDynamic Static {} = False


renderPattern :: FlatResource String -> String
renderPattern fr@FlatResource {frCheck, frDispatch} =
  concat $
    concat
      [ if frCheck then [] else ["!"]
      , case patternPieces fr of
          [] -> case frDispatch of
            Subsite {} -> []
            _ -> ["/"]
          pieces -> pieces
      , case frDispatch of
          Methods {methodsMulti} ->
            case methodsMulti of
              Nothing -> []
              Just t -> ["/+", t]
          Subsite {} -> ["/**"]
      ]


-- | The pattern of a route into a subsite, to which patterns of routes inside the subsite are appended.
renderSubsitePatternBase :: FlatResource String -> String
renderSubsitePatternBase fr@FlatResource {frCheck} =
  concat $ (if frCheck then [] else ["!"]) <> patternPieces fr


patternPieces :: FlatResource String -> [String]
patternPieces FlatResource {frParentPieces, frPieces} =
  concatMap routePortionSection $ concatMap snd frParentPieces <> frPieces
  where
    routePortionSection :: Piece String -> [String]
    routePortionSection (Static t) = ["/", t]
    routePortionSection (Dynamic t) = ["/#{", t, "}"]


-- | @http.handler@ – Yesod route type name (custom attribute).
httpHandlerKey :: AttributeKey Text
httpHandlerKey = AttributeKey "http.handler"


data RouteRenderer site = RouteRenderer
  { nameRender :: Route site -> T.Text
  , pathRender :: Route site -> T.Text
  }


{- | This middleware works best when used with `OpenTelemetry.Instrumentation.Wai` middleware.

Note: span code locations reflect this middleware module rather than the
Yesod handler source location. Propagating 'HasCallStack' through Yesod's
handler monad would require upstream changes to the @yesod-core@ library.
-}

-- 'MonadTracer' is a constraint so that instances more specific than the overlappable one are used.
openTelemetryYesodMiddleware
  :: (MonadTracer (HandlerFor site), ToTypedContent res)
  => RouteRenderer site
  -> HandlerFor site res
  -> HandlerFor site res
openTelemetryYesodMiddleware rr m = do
  req <- waiRequest
  mr <- getCurrentRoute
  semanticsOptions <- liftIO getSemanticsOptions
  let mspan = requestContext req >>= Context.lookupSpan
      sharedAttributes =
        H.fromList $
          ( case httpOption semanticsOptions of
              Old -> [("http.framework", toAttribute ("yesod" :: Text))]
              Stable -> [(unkey SC.webengine_name, toAttribute ("yesod" :: Text))]
              StableAndOld ->
                [ ("http.framework", toAttribute ("yesod" :: Text))
                , (unkey SC.webengine_name, toAttribute ("yesod" :: Text))
                ]
          )
            <> catMaybes
              [ do
                  r <- mr
                  Just (unkey SC.http_route, toAttribute $ pathRender rr r)
              , do
                  r <- mr
                  Just (unkey httpHandlerKey, toAttribute $ nameRender rr r)
              , do
                  ff <- lookup "X-Forwarded-For" $ requestHeaders req
                  case httpOption semanticsOptions of
                    Stable -> Just (unkey SC.client_address, toAttribute $ T.decodeUtf8 ff)
                    StableAndOld -> Just (unkey SC.client_address, toAttribute $ T.decodeUtf8 ff)
                    Old -> Nothing
              , do
                  ff <- lookup "X-Forwarded-For" $ requestHeaders req
                  case httpOption semanticsOptions of
                    Stable -> Nothing
                    StableAndOld -> Just ("http.client_ip", toAttribute $ T.decodeUtf8 ff)
                    Old -> Just ("http.client_ip", toAttribute $ T.decodeUtf8 ff)
              ]
      args =
        defaultSpanArguments
          { kind = maybe Server (const Internal) mspan
          , attributes = sharedAttributes
          }
  let method_ = T.decodeUtf8 $ requestMethod req
      yesodSpanName = case mr of
        Just r -> method_ <> " " <> pathRender rr r
        Nothing -> method_
  case mspan of
    Nothing -> do
      eResult <- inSpan' yesodSpanName args $ \s -> do
        catch (Right <$> withHandlerSpan s m) $ \e -> do
          when (isInternalError e) $ throwIO e
          pure (Left (e :: HandlerContents))
      case eResult of
        Left hc -> throwIO hc
        Right normal -> pure normal
    Just waiSpan -> do
      addAttributes waiSpan sharedAttributes

      -- Explicitly record any exceptions here. When Yesod is in use, exceptions
      -- are handled as error-pages before reaching the WAI middleware's inSpan,
      -- meaning the exception details would not be otherwise attached.
      withException (withHandlerSpan waiSpan m) $ \ex -> do
        when (shouldMarkException ex) $ do
          addAttributes waiSpan (H.singleton (unkey SC.error_type) (toAttribute (exceptionTypeName ex)))
          recordException waiSpan mempty Nothing ex
          setStatus waiSpan $ Error $ T.pack $ displayException ex


handlerSpanKey :: V.Key Span
handlerSpanKey = unsafePerformIO V.newKey
{-# NOINLINE handlerSpanKey #-}


withHandlerSpan :: Span -> HandlerFor site a -> HandlerFor site a
withHandlerSpan s (HandlerFor f) = HandlerFor $ \hd ->
  let yreq = handlerRequest hd
      wreq = reqWaiRequest yreq
  in f hd {handlerRequest = yreq {reqWaiRequest = wreq {vault = V.insert handlerSpanKey s (vault wreq)}}}


{- | The span 'openTelemetryYesodMiddleware' records the current request to:
the span of `OpenTelemetry.Instrumentation.Wai` middleware if any, or the span
created by 'openTelemetryYesodMiddleware' otherwise.

Returns 'Nothing' outside 'openTelemetryYesodMiddleware'.
-}
getHandlerSpan :: (MonadHandler m) => m (Maybe Span)
getHandlerSpan = V.lookup handlerSpanKey . vault <$> waiRequest


exceptionTypeName :: SomeException -> Text
exceptionTypeName (SomeException e) = T.pack $ show $ typeOf e


shouldMarkException :: SomeException -> Bool
shouldMarkException = maybe True isInternalError . fromException


-- We want to mark the span as an error if it's an InternalError, the other
-- HCError values are 4xx status codes which don't really count as a server
-- error in OpenTelemetry spec parlance.
isInternalError :: HandlerContents -> Bool
isInternalError = \case
  HCError (InternalError _) -> True
  _ -> False
