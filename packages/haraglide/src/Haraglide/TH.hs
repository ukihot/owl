{-# LANGUAGE TemplateHaskellQuotes #-}

{- |
Module      : Haraglide.TH
Description : Compile-time generation of typed message functions.

Place a splice in one module per locale:

@
{-\# LANGUAGE OverloadedStrings \#-}
{-\# LANGUAGE TemplateHaskell \#-}
module Messages.En where

import Haraglide.TH

\$(haraglideLocale defaultSettings
    { settingsDirectory = "messages"
    , settingsLocale = "en"
    , settingsBaseLocale = "en"
    })
@

The splice reads the JSON definitions, validates the locale against
the base locale, registers the files as build dependencies, and emits
one typed function per message plus a segment version, a
@fallbackKeys@ constant, and a dynamic @catalog@. No generated source
is ever committed.

For very large catalogs, split generation across modules by
namespace with 'settingsNamespace', so no single module carries tens
of thousands of declarations.
-}
module Haraglide.TH
    ( Settings (..)
    , defaultSettings
    , haraglideLocale
    , haraglideDispatcher
    )
where

import Control.Monad (unless)
import Data.List (isPrefixOf)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (addDependentFile)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Haraglide.Internal.Load (catalogPath, readCatalogFile)
import Haraglide.Internal.Model
import Haraglide.Locale (Locale, localeLanguage, localeTag, mkLocale)
import Haraglide.Plural (PluralCategory (..), parseCategory)
import Haraglide.Segment (RenderParam (..), Segment (..))

import Haraglide.Catalog qualified as Catalog


-- | Generation settings. Start from 'defaultSettings' and override.
data Settings = Settings {
    settingsDirectory :: FilePath
    , -- Directory holding @<locale>.json@ files.
      settingsLocale :: Text
    -- ^ The locale to generate (ignored by 'haraglideDispatcher').
    , settingsBaseLocale :: Text
    -- ^ The base locale: parameter definitions live there.
    , settingsNamespace :: [Text]
    {- ^ Generate only this namespace subtree; function names are
    relative to it. Use this to shard large catalogs across modules.
    -}
    , settingsGenerateSegments :: Bool
    -- ^ Generate the @<name>Segments@ version of each message.
    , settingsGenerateCatalog :: Bool
    {- ^ Generate the dynamic @catalog@ value. Disable it for very
    large catalogs if compile time matters more than dynamic
    lookup.
    -}
    , settingsPluralCategories :: [(Text, [Text])]
    {- ^ Plural categories for locales without a built-in table,
    by locale tag, e.g. @[("fr", ["one", "many", "other"])]@.
    -}
    , settingsPluralRuleFunction :: Maybe String
    {- ^ Fully qualified name of a function
    @Integer -> PluralCategory@ for locales using
    'settingsPluralCategories'. It must be in scope where the
    splice is used.
    -}
    }
    deriving stock (Eq, Show)


-- | Default generation settings; override fields as needed.
defaultSettings :: Settings
defaultSettings =
    Settings {
        settingsDirectory = "messages"
        , settingsLocale = "en"
        , settingsBaseLocale = "en"
        , settingsNamespace = []
        , settingsGenerateSegments = True
        , settingsGenerateCatalog = True
        , settingsPluralCategories = []
        , settingsPluralRuleFunction = Nothing
        }


{- | Generate the message functions for one locale into the current
module.
-}
haraglideLocale :: Settings -> Q [Dec]
haraglideLocale settings = do
    (base, target) <- loadPair settings (settingsLocale settings)
    let
        resolved = resolveForGeneration base target
        selected = selectNamespace settings resolved
        fallbacks =
            [ key
            | (key, msg) <- Map.toList (catalogMessages target)
            , isFallback msg
            , settingsNamespace settings `isPrefixOf` messagePath msg
            ]
    messageDecs <- concat <$> traverse (messageDecsFor settings) (Map.elems selected)
    pure
        ( messageDecs
            <> fallbackDecs fallbacks
            <> if settingsGenerateCatalog settings
                then catalogDecs settings selected
                else []
        )
    where
        isFallback msg = case messageBody msg of
            FallbackBody _ -> True
            _ -> False


{- | Generate locale-dispatching functions for the given locales.
The dispatcher includes every listed locale's text; import it only
where that is wanted. Unknown locales yield base-locale text.
-}
haraglideDispatcher :: Settings -> [Text] -> Q [Dec]
haraglideDispatcher settings locales = do
    unless (not (null locales)) $
        fail "haraglideDispatcher needs at least one locale"
    base <- loadBase settings
    resolvedByLocale <-
        traverse
            ( \locale -> do
                target <- loadTarget settings base locale
                pure (locale, resolveForGeneration base target)
            )
            locales
    let
        baseResolved = resolveForGeneration base base
        selectedBase = selectNamespace settings baseResolved
    concat
        <$> traverse
            (dispatcherDecsFor settings resolvedByLocale)
            (Map.elems selectedBase)


-- Loading and validation -------------------------------------------------

loadBase :: Settings -> Q CatalogDef
loadBase settings = loadCatalog settings True (settingsBaseLocale settings)


loadTarget :: Settings -> CatalogDef -> Text -> Q CatalogDef
loadTarget settings base locale
    | locale == settingsBaseLocale settings = pure base
    | otherwise = do
        target <- loadCatalog settings False locale
        case validateCatalog base target of
            [] -> pure target
            errs -> fail (renderErrors errs)


loadPair :: Settings -> Text -> Q (CatalogDef, CatalogDef)
loadPair settings locale = do
    base <- loadBase settings
    target <- loadTarget settings base locale
    pure (base, target)


loadCatalog :: Settings -> Bool -> Text -> Q CatalogDef
loadCatalog settings isBase locale = do
    path <- case catalogPath (settingsDirectory settings) locale of
        Right path -> pure path
        Left problem -> fail problem
    addDependentFile path
    bytes <- runIO (readCatalogFile locale path) >>= either fail pure
    categories <- customCategories settings
    case parseCatalogWithNamespace categories isBase (settingsNamespace settings) locale bytes of
        Right def -> pure def
        Left errs -> fail (renderErrors errs)


customCategories :: Settings -> Q [(Text, [PluralCategory])]
customCategories settings =
    traverse convert (settingsPluralCategories settings)
    where
        convert (locale, names) = case traverse parseCategory names of
            Just categories
                | Other `elem` categories -> pure (locale, categories)
                | otherwise ->
                    fail
                        ( "plural categories for "
                            <> T.unpack locale
                            <> " must include \"other\""
                        )
            Nothing ->
                fail
                    ( "unknown plural category in settingsPluralCategories for "
                        <> T.unpack locale
                    )


renderErrors :: [CatalogError] -> String
renderErrors errs =
    "haraglide: "
        <> show (length errs)
        <> " problem(s) in message definitions:\n"
        <> T.unpack (T.intercalate "\n" (map renderCatalogError errs))


selectNamespace :: Settings -> Map Text MessageDef -> Map Text MessageDef
selectNamespace settings messages =
    Map.filter
        (\msg -> settingsNamespace settings `isPrefixOf` messagePath msg)
        messages


relativePath :: Settings -> MessageDef -> [Text]
relativePath settings msg =
    drop (length (settingsNamespace settings)) (messagePath msg)


-- Message functions ------------------------------------------------------

messageDecsFor :: Settings -> MessageDef -> Q [Dec]
messageDecsFor settings msg = do
    let
        fnName = mkName (T.unpack (functionNameFor (relativePath settings msg)))
        params = Map.toList (messageParams msg)
        argNames = map (argName msg . fst) params
        sig = SigD fnName (functionType params)
        fun =
            FunD
                fnName
                [ Clause
                    (map VarP argNames)
                    (NormalB (bodyExpr settings msg argFor))
                    []
                ]
        argFor name = VarE (argName msg name)
    segmentDecs <-
        if settingsGenerateSegments settings
            then do
                let
                    segName =
                        mkName
                            ( T.unpack
                                (functionNameFor (relativePath settings msg))
                                <> "Segments"
                            )
                pure
                    [ SigD segName (segmentsType params)
                    , FunD
                        segName
                        [ Clause
                            (map VarP argNames)
                            (NormalB (segmentsExpr settings msg argFor))
                            []
                        ]
                    ]
            else pure []
    pure (sig : fun : segmentDecs)


argName :: MessageDef -> Text -> Name
argName msg param
    | param `elem` usedHoles (messageBody msg) = mkName (T.unpack param)
    | otherwise = mkName ("_" <> T.unpack param)


functionType :: [(Text, ParamType)] -> Type
functionType params =
    foldr (AppT . AppT ArrowT . paramType) (ConT ''Text) params


segmentsType :: [(Text, ParamType)] -> Type
segmentsType params =
    foldr
        (AppT . AppT ArrowT . paramType)
        (AppT ListT (ConT ''Segment))
        params


paramType :: (Text, ParamType) -> Type
paramType (_, ty) = case ty of
    PText -> ConT ''Text
    PString -> ConT ''String
    PInt -> ConT ''Int
    PInteger -> ConT ''Integer
    PDouble -> ConT ''Double
    PBool -> ConT ''Bool
    PCustom name -> ConT (mkName (T.unpack name))


bodyExpr :: Settings -> MessageDef -> (Text -> Exp) -> Exp
bodyExpr settings msg argFor = case messageBody msg of
    TextBody parts -> renderParts argFor parts
    PluralBody param forms ->
        pluralExpr settings msg param forms (renderParts argFor)
    SelectBody param forms -> selectExpr argFor param forms
    FallbackBody _ -> LitE (StringL "")


segmentsExpr :: Settings -> MessageDef -> (Text -> Exp) -> Exp
segmentsExpr settings msg argFor = case messageBody msg of
    TextBody parts -> segmentParts argFor parts
    PluralBody param forms ->
        pluralExpr settings msg param forms (segmentParts argFor)
    SelectBody param forms -> selectExprWith argFor param forms segmentParts
    FallbackBody _ -> ListE []


renderParts :: (Text -> Exp) -> [Part] -> Exp
renderParts argFor parts = case map partExpr parts of
    [] -> LitE (StringL "")
    [single] -> single
    exprs -> AppE (VarE 'T.concat) (ListE exprs)
    where
        partExpr = \case
            LitPart lit -> LitE (StringL (T.unpack lit))
            HolePart name -> AppE (VarE 'renderParam) (argFor name)


segmentParts :: (Text -> Exp) -> [Part] -> Exp
segmentParts argFor parts = ListE (map partExpr parts)
    where
        partExpr = \case
            LitPart lit -> AppE (ConE 'TextSegment) (LitE (StringL (T.unpack lit)))
            HolePart name ->
                AppE
                    ( AppE
                        (ConE 'PlaceholderSegment)
                        (LitE (StringL (T.unpack name)))
                    )
                    (AppE (VarE 'renderParam) (argFor name))


selectExpr :: (Text -> Exp) -> Text -> Map Text [Part] -> Exp
selectExpr argFor param forms = selectExprWith argFor param forms renderParts


selectExprWith
    :: (Text -> Exp)
    -> Text
    -> Map Text [Part]
    -> ((Text -> Exp) -> [Part] -> Exp)
    -> Exp
selectExprWith argFor param forms render =
    foldr
        branch
        (render argFor (Map.findWithDefault [] "$default" forms))
        [ (key, parts)
        | (key, parts) <- Map.toList forms
        , key /= "$default"
        ]
    where
        branch (key, parts) rest =
            CondE
                ( InfixE
                    (Just (argFor param))
                    (VarE '(==))
                    (Just (LitE (StringL (T.unpack key))))
                )
                (render argFor parts)
                rest


{- | Branch on plural category. Built-in locales compile to a direct
comparison; custom locales call the supplied rule function.
-}
pluralExpr
    :: Settings
    -> MessageDef
    -> Text
    -> Map PluralCategory [Part]
    -> ([Part] -> Exp)
    -> Exp
pluralExpr settings msg param forms render
    | usesCustomRule settings =
        case settingsPluralRuleFunction settings of
            Just fn ->
                CaseE
                    ( AppE
                        (VarE (mkName fn))
                        (AppE (VarE 'toInteger) (VarE (argName msg param)))
                    )
                    ( [ Match
                            (ConP (categoryConstructor category) [] [])
                            (NormalB (render parts))
                            []
                      | (category, parts) <- Map.toList forms
                      ]
                        <> [ Match
                                WildP
                                (NormalB (render otherParts))
                                []
                           ]
                    )
            Nothing ->
                -- loadCatalog already rejected this; keep generation total.
                render otherParts
    | language == "en" =
        CondE
            ( InfixE
                (Just (AppE (VarE 'abs) (VarE (argName msg param))))
                (VarE '(==))
                (Just (LitE (IntegerL 1)))
            )
            (render (Map.findWithDefault otherParts One forms))
            (render otherParts)
    | otherwise = render otherParts
    where
        otherParts = Map.findWithDefault [] Other forms
        language = case mkLocale (settingsLocale settings) of
            Just locale -> localeLanguage locale
            Nothing -> settingsLocale settings


usesCustomRule :: Settings -> Bool
usesCustomRule settings =
    settingsLocale settings
        `elem` map fst (settingsPluralCategories settings)


categoryConstructor :: PluralCategory -> Name
categoryConstructor = \case
    Zero -> 'Zero
    One -> 'One
    Two -> 'Two
    Few -> 'Few
    Many -> 'Many
    Other -> 'Other


-- fallbackKeys and catalog ----------------------------------------------

fallbackDecs :: [Text] -> [Dec]
fallbackDecs keys =
    [ SigD (mkName "fallbackKeys") (AppT ListT (ConT ''Text))
    , FunD
        (mkName "fallbackKeys")
        [ Clause
            []
            (NormalB (ListE (map (LitE . StringL . T.unpack) keys)))
            []
        ]
    ]


catalogDecs :: Settings -> Map Text MessageDef -> [Dec]
catalogDecs settings messages =
    [ SigD (mkName "catalog") (ConT ''Catalog.Catalog)
    , FunD
        (mkName "catalog")
        [ Clause
            []
            ( NormalB
                ( AppE
                    (VarE 'Catalog.catalogFromFunctions)
                    (ListE (map (catalogEntry settings) (Map.elems messages)))
                )
            )
            []
        ]
    ]


catalogEntry :: Settings -> MessageDef -> Exp
catalogEntry settings msg =
    TupE
        [ Just (LitE (StringL (T.unpack (T.intercalate "." (messagePath msg)))))
        , Just renderer
        ]
    where
        fnName = mkName (T.unpack (functionNameFor (relativePath settings msg)))
        params = Map.toList (messageParams msg)
        renderer
            | any (isCustom . snd) params =
                LamE [WildP] (ConE 'Nothing)
            | null params =
                LamE [WildP] (AppE (ConE 'Just) (VarE fnName))
            | otherwise =
                LamE
                    [VarP (mkName "params")]
                    ( foldl'
                        applyParam
                        (AppE (ConE 'Just) (VarE fnName))
                        params
                    )
        isCustom = \case
            PCustom _ -> True
            _ -> False
        applyParam acc (name, ty) =
            InfixE
                (Just acc)
                (VarE '(<*>))
                (Just (paramLookup name ty))
        paramLookup name ty =
            let
                lookupExpr =
                    AppE
                        (AppE (VarE 'Map.lookup) (LitE (StringL (T.unpack name))))
                        (VarE (mkName "params"))
            in
                case ty of
                    PText -> lookupExpr
                    PString ->
                        InfixE
                            (Just (VarE 'T.unpack))
                            (VarE '(<$>))
                            (Just lookupExpr)
                    PInt -> bindParse 'Catalog.parseIntParam lookupExpr
                    PInteger -> bindParse 'Catalog.parseIntegerParam lookupExpr
                    PDouble -> bindParse 'Catalog.parseDoubleParam lookupExpr
                    PBool -> bindParse 'Catalog.parseBoolParam lookupExpr
                    PCustom _ -> ConE 'Nothing
        bindParse parser lookupExpr =
            InfixE
                (Just lookupExpr)
                (VarE '(>>=))
                (Just (VarE parser))


-- Dispatcher -------------------------------------------------------------

dispatcherDecsFor
    :: Settings
    -> [(Text, Map Text MessageDef)]
    -> MessageDef
    -> Q [Dec]
dispatcherDecsFor settings resolvedByLocale baseMsg = do
    let
        fnName =
            mkName (T.unpack (functionNameFor (relativePath settings baseMsg)))
        params = Map.toList (messageParams baseMsg)
        argNames = map (argName baseMsg . fst) params
        localeVar = mkName "locale"
        sig =
            SigD
                fnName
                ( AppT
                    (AppT ArrowT (ConT ''Locale))
                    (functionType params)
                )
        branches =
            [ ( locale
              , bodyExpr
                    settings {settingsLocale = locale}
                    msg
                    (\name -> VarE (argName baseMsg name))
              )
            | (locale, resolved) <- resolvedByLocale
            , Just msg <- [Map.lookup key resolved]
            ]
        key = T.intercalate "." (messagePath baseMsg)
        baseBody =
            bodyExpr settings baseMsg (\name -> VarE (argName baseMsg name))
        dispatch =
            foldr
                branch
                baseBody
                [ (locale, body)
                | (locale, body) <- branches
                , locale /= settingsBaseLocale settings
                ]
        branch (locale, body) rest =
            CondE
                ( InfixE
                    (Just (AppE (VarE 'localeTag) (VarE localeVar)))
                    (VarE '(==))
                    (Just (LitE (StringL (T.unpack locale))))
                )
                body
                rest
    pure
        [ sig
        , FunD
            fnName
            [ Clause
                (VarP localeVar : map VarP argNames)
                (NormalB dispatch)
                []
            ]
        ]
