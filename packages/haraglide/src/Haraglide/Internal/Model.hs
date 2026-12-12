{- |
Module      : Haraglide.Internal.Model
Description : Message catalog model, parsing, and cross-locale validation.

Catalogs are flattened into a @Map@ keyed by dotted path as they are
parsed. Cross-locale validation is a single merge of the two maps, so
checking a catalog is linearithmic in the number of messages and never
quadratic, however large the catalog grows.
-}
module Haraglide.Internal.Model
    ( ParamType (..)
    , paramTypeName
    , Part (..)
    , MessageBody (..)
    , MessageDef (..)
    , CatalogDef (..)
    , CatalogError (..)
    , renderCatalogError
    , parseCatalog
    , parseCatalogWith
    , parseCatalogWithNamespace
    , validateCatalog
    , resolveForGeneration
    , functionNameFor
    , isValidKey
    , isValidParamName
    , usedHoles
    )
where

import Data.ByteString (ByteString)
import Data.Char (isAlpha, isAlphaNum, isLower, toLower, toUpper)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)

import Data.Map.Merge.Strict qualified as Merge
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Haraglide.Internal.Json (JVal (..), parseJsonAtPath, renderParseError)
import Haraglide.Locale (mkLocale)
import Haraglide.Plural
    ( PluralCategory (..)
    , categoryName
    , parseCategory
    , pluralCategoriesFor
    )


-- | A declared parameter type.
data ParamType
    = PText
    | PString
    | PInt
    | PInteger
    | PDouble
    | PBool
    | -- | A user type, by fully qualified name, e.g. @Data.Time.Day@.
      PCustom Text
    deriving stock (Eq, Ord, Show)


-- | The JSON name of a parameter type.
paramTypeName :: ParamType -> Text
paramTypeName = \case
    PText -> "Text"
    PString -> "String"
    PInt -> "Int"
    PInteger -> "Integer"
    PDouble -> "Double"
    PBool -> "Bool"
    PCustom name -> "custom:" <> name


-- | A piece of a message body.
data Part
    = LitPart Text
    | HolePart Text
    deriving stock (Eq, Show)


-- | The body of a message definition.
data MessageBody
    = TextBody [Part]
    | PluralBody Text (Map PluralCategory [Part])
    | -- | Select forms; the @$default@ form is stored under @"$default"@.
      SelectBody Text (Map Text [Part])
    | -- | An explicit fallback declaration naming the base locale.
      FallbackBody Text
    deriving stock (Eq, Show)


-- | One message definition.
data MessageDef = MessageDef {
    messagePath :: [Text]
    , messageParams :: Map Text ParamType
    , messageParamsDeclared :: Bool
    , messageBody :: MessageBody
    }
    deriving stock (Eq, Show)


-- | A parsed message catalog for one locale.
data CatalogDef = CatalogDef {
    catalogLocale :: Text
    , catalogMessages :: Map Text MessageDef
    }
    deriving stock (Eq, Show)


-- | A validation failure in a message catalog.
data CatalogError = CatalogError {
    errorLocale :: Text
    , errorPath :: Text
    , errorMessage :: Text
    }
    deriving stock (Eq, Show)


{- | Render a catalog error for display.

Catalog-derived strings (key names, field names, type names) are
echoed in errors, so control characters are escaped: a hostile or
careless catalog must not inject terminal escapes or fake log lines
into build output.
-}
renderCatalogError :: CatalogError -> Text
renderCatalogError err =
    escapeControls
        ( errorLocale err
            <> ".json: "
            <> (if T.null (errorPath err) then "(root)" else errorPath err)
            <> ": "
            <> errorMessage err
        )


escapeControls :: Text -> Text
escapeControls = T.concatMap escape
    where
        escape c
            | c == '\n' = "\\n"
            | c == '\r' = "\\r"
            | c == '\t' = "\\t"
            | c < ' ' || c == '\DEL' =
                "\\u" <> T.pack (pad (showHex (fromEnum c)))
            | otherwise = T.singleton c
        pad hex = replicate (4 - length hex) '0' <> hex
        showHex n
            | n < 16 = [digit n]
            | otherwise = showHex (n `div` 16) <> [digit (n `mod` 16)]
        digit n = "0123456789abcdef" !! n


-- | Parse a catalog with base-locale semantics and built-in plural tables.
parseCatalog :: Text -> ByteString -> Either [CatalogError] CatalogDef
parseCatalog = parseCatalogWith [] True


{- | Parse a catalog.

The first argument supplies plural categories for locales without a
built-in table (by locale tag). The second says whether this is the
base locale, whose parameter declarations are authoritative.
-}
parseCatalogWith
    :: [(Text, [PluralCategory])]
    -> Bool
    -> Text
    -> ByteString
    -> Either [CatalogError] CatalogDef
parseCatalogWith customCategories isBase =
    parseCatalogWithNamespace customCategories isBase []


{- | Parse only one namespace subtree of a catalog. Sibling
namespaces are skipped by byte scanning (see
'Haraglide.Internal.Json.parseJsonAtPath'), so sharding a large
catalog across modules does not re-parse every message per module.
Message paths in the result are full paths including the namespace.
-}
parseCatalogWithNamespace
    :: [(Text, [PluralCategory])]
    -> Bool
    -> [Text]
    -> Text
    -> ByteString
    -> Either [CatalogError] CatalogDef
parseCatalogWithNamespace customCategories isBase namespace locale bytes =
    case parseJsonAtPath namespace bytes of
        Left parseErr ->
            Left [CatalogError locale "" (renderParseError parseErr)]
        Right (JObj root) ->
            let
                (messages, errs) = walk namespace root
                collisionErrs = nameCollisions locale messages
            in
                if null errs && null collisionErrs
                    then
                        Right
                            CatalogDef {
                                catalogLocale = locale
                                , catalogMessages =
                                    Map.fromList
                                        [ (dotted (messagePath msg), msg)
                                        | msg <- messages
                                        ]
                                }
                    else Left (errs <> collisionErrs)
        Right _ ->
            Left
                [ CatalogError
                    locale
                    ""
                    "the top level must be a JSON object of messages"
                ]
    where
        dotted = T.intercalate "."
        errAt path msg = CatalogError locale (dotted path) msg

        walk :: [Text] -> [(Text, JVal)] -> ([MessageDef], [CatalogError])
        walk path obj
            | isMessageObject obj = parseMessage path obj
            | otherwise =
                let
                    entries = obj
                    keyErrs =
                        [ errAt (path <> [key]) (keyProblem key)
                        | (key, _) <- entries
                        , not (isValidKey key)
                        , not (isRootComment path key)
                        ]
                    reservedErrs =
                        [ errAt (path <> [key]) ("misplaced reserved field " <> key)
                        | (key, _) <- entries
                        , T.isPrefixOf "$" key
                        , not (isRootComment path key)
                        ]
                    childResults =
                        [ case value of
                            JObj child -> walk (path <> [key]) child
                            _ ->
                                ( []
                                ,
                                    [ errAt
                                        (path <> [key])
                                        "expected an object (a namespace or a message)"
                                    ]
                                )
                        | (key, value) <- entries
                        , not (T.isPrefixOf "$" key)
                        ]
                in
                    ( concatMap fst childResults
                    , duplicateErrs locale path obj <> keyErrs <> reservedErrs <> concatMap snd childResults
                    )
        isRootComment path key = null path && key == "$comment"
        isMessageObject obj =
            any
                (\(key, _) -> key `elem` messageMarkers)
                obj

        parseMessage :: [Text] -> [(Text, JVal)] -> ([MessageDef], [CatalogError])
        parseMessage path obj =
            let
                unknownErrs =
                    [ errAt
                        path
                        ( "unknown field "
                            <> key
                            <> "; messages may only contain $comment, $context, $params, $fallback, text, plural, select"
                        )
                    | key <- map fst obj
                    , key `Set.notMember` messageFields
                    ]
                commentErrs =
                    [ errAt path (field <> " must be a string")
                    | field <- ["$comment", "$context"]
                    , Just value <- [lookup field obj]
                    , not (isString value)
                    ]
                (params, paramsDeclared, paramErrs) = parseParams path obj
                (body, bodyErrs) = parseBody path obj params paramsDeclared
                unusedErrs = case body of
                    Just b
                        | isBase && paramsDeclared ->
                            let
                                used = usedHoles b
                            in
                                [ errAt
                                    path
                                    ( "parameter "
                                        <> name
                                        <> " is declared but never used; remove it or use it"
                                    )
                                | name <- Map.keys params
                                , name `Set.notMember` used
                                ]
                    _ -> []
                errs =
                    duplicateErrs locale path obj <> unknownErrs <> commentErrs <> paramErrs <> bodyErrs <> unusedErrs
            in
                case body of
                    Just b
                        | null errs ->
                            (
                                [ MessageDef {
                                    messagePath = path
                                    , messageParams = params
                                    , messageParamsDeclared = paramsDeclared
                                    , messageBody = b
                                    }
                                ]
                            , []
                            )
                    _ -> ([], errs)

        parseParams
            :: [Text] -> [(Text, JVal)] -> (Map Text ParamType, Bool, [CatalogError])
        parseParams path obj = case lookup "$params" obj of
            Nothing -> (Map.empty, False, [])
            Just (JObj entries) ->
                let
                    parsed =
                        [ (name, parseParamType path name value)
                        | (name, value) <- entries
                        ]
                    nameErrs =
                        [ errAt path ("invalid parameter name " <> name)
                        | (name, _) <- parsed
                        , not (isValidParamName name)
                        ]
                    typeErrs = [e | (_, Left e) <- parsed]
                    params =
                        Map.fromList [(name, ty) | (name, Right ty) <- parsed]
                in
                    ( params
                    , True
                    , duplicateErrs locale path entries <> nameErrs <> typeErrs
                    )
            Just _ -> (Map.empty, True, [errAt path "$params must be an object"])

        parseParamType :: [Text] -> Text -> JVal -> Either CatalogError ParamType
        parseParamType path name = \case
            JStr "Text" -> Right PText
            JStr "String" -> Right PString
            JStr "Int" -> Right PInt
            JStr "Integer" -> Right PInteger
            JStr "Double" -> Right PDouble
            JStr "Bool" -> Right PBool
            JStr raw
                | Just custom <- T.stripPrefix "custom:" raw
                , isValidCustomType custom ->
                    Right (PCustom custom)
                | otherwise ->
                    Left
                        ( errAt
                            path
                            ( "unknown parameter type "
                                <> raw
                                <> " for parameter "
                                <> name
                                <> "; expected Text, String, Int, Integer, Double, Bool, or custom:<fully qualified type>"
                            )
                        )
            _ ->
                Left
                    (errAt path ("parameter type for " <> name <> " must be a string"))

        parseBody
            :: [Text]
            -> [(Text, JVal)]
            -> Map Text ParamType
            -> Bool
            -> (Maybe MessageBody, [CatalogError])
        parseBody path obj params paramsDeclared =
            case ( lookup "$fallback" obj
                 , lookup "text" obj
                 , lookup "plural" obj
                 , lookup "select" obj
                 ) of
                (Just (JStr target), Nothing, Nothing, Nothing)
                    | isBase ->
                        ( Nothing
                        , [errAt path "the base locale cannot declare $fallback; write the base text here"]
                        )
                    | otherwise -> (Just (FallbackBody target), [])
                (Just _, _, _, _) ->
                    ( Nothing
                    , [errAt path "$fallback must be a locale string and cannot be combined with text, plural, or select"]
                    )
                (Nothing, Just (JStr text), Nothing, Nothing) ->
                    withParts path params paramsDeclared text TextBody
                (Nothing, Just _, Nothing, Nothing) ->
                    (Nothing, [errAt path "text must be a string"])
                (Nothing, Nothing, Just plural, Nothing) ->
                    parsePlural path params paramsDeclared plural
                (Nothing, Nothing, Nothing, Just select) ->
                    parseSelect path params paramsDeclared select
                (Nothing, Nothing, Nothing, Nothing) ->
                    ( Nothing
                    , [errAt path "a message needs one of text, plural, select, or $fallback"]
                    )
                _ ->
                    ( Nothing
                    , [errAt path "a message may have only one of text, plural, select"]
                    )

        withParts path params paramsDeclared text wrap =
            case parseParts text of
                Left problem -> (Nothing, [errAt path problem])
                Right parts ->
                    let
                        errs = holeErrs path params paramsDeclared parts
                    in
                        if null errs
                            then (Just (wrap parts), [])
                            else (Nothing, errs)

        holeErrs path params paramsDeclared parts
            | isBase || paramsDeclared =
                [ errAt
                    path
                    ( "placeholder {"
                        <> hole
                        <> "} is not declared in $params"
                    )
                | hole <- holesOf parts
                , hole `Map.notMember` params
                ]
            | otherwise = []

        parsePlural path params paramsDeclared = \case
            JObj fields ->
                let
                    unknownErrs =
                        [ errAt path ("unknown field " <> key <> " in plural")
                        | key <- map fst fields
                        , key /= "param" && key /= "forms"
                        ]
                in
                    case (lookup "param" fields, lookup "forms" fields) of
                        (Just (JStr param), Just (JObj forms)) ->
                            let
                                paramErrs = pluralParamErrs path params paramsDeclared param
                                (parsedForms, formErrs) =
                                    parseForms path params paramsDeclared forms parseCategoryKey
                                categoryErrs = pluralCategoryErrs path parsedForms
                                errs =
                                    duplicateErrs locale path fields
                                        <> duplicateErrs locale path forms
                                        <> unknownErrs
                                        <> paramErrs
                                        <> formErrs
                                        <> categoryErrs
                            in
                                if null errs
                                    then
                                        ( Just
                                            ( PluralBody
                                                param
                                                (Map.fromList parsedForms)
                                            )
                                        , []
                                        )
                                    else (Nothing, errs)
                        _ ->
                            ( Nothing
                            , [errAt path "plural needs a string \"param\" and an object \"forms\""]
                            )
            _ -> (Nothing, [errAt path "plural must be an object"])

        parseCategoryKey path key = case parseCategory key of
            Just category -> Right category
            Nothing ->
                Left
                    ( errAt
                        path
                        ( "unknown plural category "
                            <> key
                            <> "; expected zero, one, two, few, many, or other"
                        )
                    )

        pluralParamErrs path params paramsDeclared param
            | not (isBase || paramsDeclared) = []
            | otherwise = case Map.lookup param params of
                Nothing ->
                    [errAt path ("plural param " <> param <> " is not declared in $params")]
                Just ty
                    | ty == PInt || ty == PInteger -> []
                    | otherwise ->
                        [ errAt
                            path
                            ( "plural param "
                                <> param
                                <> " must be Int or Integer, not "
                                <> paramTypeName ty
                            )
                        ]

        pluralCategoryErrs path parsedForms =
            case requiredCategories of
                Nothing ->
                    [ errAt
                        path
                        ( "no plural rules are built in for locale "
                            <> locale
                            <> "; supply them via settingsPluralCategories and settingsPluralRuleFunction"
                        )
                    ]
                Just required ->
                    let
                        present = Set.fromList (map fst parsedForms)
                        requiredSet = Set.fromList required
                        missing = Set.toList (requiredSet `Set.difference` present)
                        extra = Set.toList (present `Set.difference` requiredSet)
                    in
                        [ errAt
                            path
                            ( "missing plural form \""
                                <> categoryName category
                                <> "\" required for locale "
                                <> locale
                            )
                        | category <- missing
                        ]
                            <> [ errAt
                                    path
                                    ( "plural form \""
                                        <> categoryName category
                                        <> "\" does not exist for locale "
                                        <> locale
                                        <> "; remove it"
                                    )
                               | category <- extra
                               ]

        requiredCategories :: Maybe [PluralCategory]
        requiredCategories =
            case lookup locale customCategories of
                Just categories -> Just categories
                Nothing -> mkLocale locale >>= pluralCategoriesFor

        parseSelect path params paramsDeclared = \case
            JObj fields ->
                let
                    unknownErrs =
                        [ errAt path ("unknown field " <> key <> " in select")
                        | key <- map fst fields
                        , key /= "param" && key /= "forms"
                        ]
                in
                    case (lookup "param" fields, lookup "forms" fields) of
                        (Just (JStr param), Just (JObj forms)) ->
                            let
                                paramErrs = selectParamErrs path params paramsDeclared param
                                (parsedForms, formErrs) =
                                    parseForms
                                        path
                                        params
                                        paramsDeclared
                                        forms
                                        (\_ key -> Right key)
                                defaultErrs =
                                    [ errAt
                                        path
                                        "select forms must include \"$default\" so the generated function is total"
                                    | "$default" `notElem` map fst forms
                                    ]
                                errs =
                                    duplicateErrs locale path fields
                                        <> duplicateErrs locale path forms
                                        <> unknownErrs
                                        <> paramErrs
                                        <> formErrs
                                        <> defaultErrs
                            in
                                if null errs
                                    then
                                        (Just (SelectBody param (Map.fromList parsedForms)), [])
                                    else (Nothing, errs)
                        _ ->
                            ( Nothing
                            , [errAt path "select needs a string \"param\" and an object \"forms\""]
                            )
            _ -> (Nothing, [errAt path "select must be an object"])

        selectParamErrs path params paramsDeclared param
            | not (isBase || paramsDeclared) = []
            | otherwise = case Map.lookup param params of
                Nothing ->
                    [errAt path ("select param " <> param <> " is not declared in $params")]
                Just PText -> []
                Just ty ->
                    [ errAt
                        path
                        ( "select param "
                            <> param
                            <> " must be Text, not "
                            <> paramTypeName ty
                        )
                    ]

        parseForms
            :: [Text]
            -> Map Text ParamType
            -> Bool
            -> [(Text, JVal)]
            -> ([Text] -> Text -> Either CatalogError k)
            -> ([(k, [Part])], [CatalogError])
        parseForms path params paramsDeclared forms parseKey =
            let
                results =
                    [ parseForm key value
                    | (key, value) <- forms
                    ]
            in
                ( [form | Right form <- results]
                , [e | Left e <- results]
                )
            where
                parseForm key value = do
                    parsedKey <- parseKey path key
                    text <- case value of
                        JStr t -> Right t
                        _ -> Left (errAt path ("form " <> key <> " must be a string"))
                    parts <- case parseParts text of
                        Left problem -> Left (errAt path problem)
                        Right parts -> Right parts
                    case holeErrs path params paramsDeclared parts of
                        [] -> Right (parsedKey, parts)
                        (e : _) -> Left e

        isString = \case
            JStr _ -> True
            _ -> False

        keyProblem key =
            "invalid key "
                <> T.pack (show key)
                <> "; keys must start with a letter and contain only letters, digits, '-' and '_'"


messageMarkers :: [Text]
messageMarkers = ["text", "plural", "select", "$fallback", "$params", "$context"]


messageFields :: Set Text
messageFields =
    Set.fromList
        ["$comment", "$context", "$params", "$fallback", "text", "plural", "select"]


duplicateErrs :: Text -> [Text] -> [(Text, JVal)] -> [CatalogError]
duplicateErrs locale path entries =
    [ CatalogError
        locale
        (T.intercalate "." path)
        ("duplicate key " <> T.pack (show key))
    | key <- duplicates
    ]
    where
        keys = map fst entries
        duplicates
            | length keys <= 8 = smallDuplicates keys
            | otherwise =
                snd
                    ( foldl'
                        ( \(seen, dups) key ->
                            if key `Set.member` seen
                                then (seen, key : dups)
                                else (Set.insert key seen, dups)
                        )
                        (Set.empty, [])
                        keys
                    )
        smallDuplicates [] = []
        smallDuplicates (key : rest)
            | key `elem` rest = key : smallDuplicates (filter (/= key) rest)
            | otherwise = smallDuplicates rest


nameCollisions :: Text -> [MessageDef] -> [CatalogError]
nameCollisions locale messages =
    [ CatalogError
        locale
        (T.intercalate "." (messagePath msg))
        ( "generated function name "
            <> name
            <> " collides with another message or a reserved name; rename one of the keys"
        )
    | (name, msg) <- generatedNames
    , name `Set.member` duplicatedNames
    ]
    where
        generatedNames =
            concatMap
                ( \msg ->
                    let
                        fn = functionNameFor (messagePath msg)
                    in
                        [(fn, msg), (fn <> "Segments", msg)]
                )
                messages
                <> [("fallbackKeys", dummy), ("catalog", dummy)]
        dummy =
            MessageDef {
                messagePath = []
                , messageParams = Map.empty
                , messageParamsDeclared = False
                , messageBody = TextBody []
                }
        counts =
            Map.fromListWith
                (+)
                [(name, 1 :: Int) | (name, _) <- generatedNames]
        duplicatedNames =
            Set.fromList
                [name | (name, count) <- Map.toList counts, count > 1]


{- | Validate a target catalog against the base catalog.
One merge over both maps; errors are collected, not short-circuited.
-}
validateCatalog :: CatalogDef -> CatalogDef -> [CatalogError]
validateCatalog base target =
    concat
        . Map.elems
        $ Merge.merge
            (Merge.mapMissing missing)
            (Merge.mapMissing extra)
            (Merge.zipWithMatched matched)
            (catalogMessages base)
            (catalogMessages target)
    where
        errAt path msg = CatalogError (catalogLocale target) path msg
        missing path _ =
            [ errAt
                path
                ( "missing translation; add it or declare \"$fallback\": \""
                    <> catalogLocale base
                    <> "\""
                )
            ]
        extra path _ =
            [ errAt
                path
                "this key does not exist in the base locale; remove it or add it to the base first"
            ]
        matched path baseMsg targetMsg =
            baseFallbackErrs path baseMsg
                <> case messageBody targetMsg of
                    FallbackBody fallbackLocale
                        | fallbackLocale == catalogLocale base -> []
                        | otherwise ->
                            [ errAt
                                path
                                ( "$fallback must name the base locale \""
                                    <> catalogLocale base
                                    <> "\", not \""
                                    <> fallbackLocale
                                    <> "\""
                                )
                            ]
                    _ ->
                        paramErrs path baseMsg targetMsg
                            <> kindErrs path baseMsg targetMsg
                            <> holeErrs' path baseMsg targetMsg
        baseFallbackErrs path baseMsg = case messageBody baseMsg of
            FallbackBody _ ->
                [ CatalogError
                    (catalogLocale base)
                    path
                    "the base locale cannot declare $fallback"
                ]
            _ -> []
        paramErrs path baseMsg targetMsg
            | messageParamsDeclared targetMsg
                && messageParams targetMsg /= messageParams baseMsg =
                [ errAt
                    path
                    "$params must match the base locale exactly, or be omitted"
                ]
            | otherwise = []
        kindErrs path baseMsg targetMsg =
            case (messageBody baseMsg, messageBody targetMsg) of
                (TextBody _, TextBody _) -> []
                (PluralBody baseParam _, PluralBody targetParam _)
                    | baseParam == targetParam -> []
                    | otherwise ->
                        [errAt path "plural param must match the base locale"]
                (SelectBody baseParam baseForms, SelectBody targetParam targetForms)
                    | baseParam /= targetParam ->
                        [errAt path "select param must match the base locale"]
                    | Map.keysSet baseForms /= Map.keysSet targetForms ->
                        [ errAt
                            path
                            "select forms must have exactly the same keys as the base locale"
                        ]
                    | otherwise -> []
                _ ->
                    [ errAt
                        path
                        "message kind (text, plural, or select) must match the base locale"
                    ]
        holeErrs' path baseMsg targetMsg =
            [ errAt
                path
                ("placeholder {" <> hole <> "} is not declared in the base $params")
            | hole <- usedHoleNames (messageBody targetMsg)
            , hole `Map.notMember` messageParams baseMsg
            ]
                <> branchParamErrs path baseMsg targetMsg
        branchParamErrs path baseMsg targetMsg =
            case messageBody targetMsg of
                PluralBody param _ -> checkParam param [PInt, PInteger] "plural"
                SelectBody param _ -> checkParam param [PText] "select"
                _ -> []
            where
                checkParam param allowed kind =
                    case Map.lookup param (messageParams baseMsg) of
                        Nothing ->
                            [errAt path (kind <> " param " <> param <> " is not declared in the base $params")]
                        Just ty
                            | ty `elem` allowed -> []
                            | otherwise ->
                                [errAt path (kind <> " param " <> param <> " has the wrong type in the base $params")]


{- | The messages to generate for a target locale, assuming validation
passed: parameters come from the base, fallbacks take the base body.
-}
resolveForGeneration :: CatalogDef -> CatalogDef -> Map Text MessageDef
resolveForGeneration base target =
    Merge.merge
        Merge.dropMissing
        Merge.dropMissing
        (Merge.zipWithMatched resolve)
        (catalogMessages base)
        (catalogMessages target)
    where
        resolve _ baseMsg targetMsg = case messageBody targetMsg of
            FallbackBody _ -> baseMsg
            _ ->
                targetMsg {
                    messageParams = messageParams baseMsg
                    , messageParamsDeclared = True
                    }


-- | Placeholder names used by a body.
usedHoles :: MessageBody -> Set Text
usedHoles = Set.fromList . usedHoleNames


holesOf :: [Part] -> [Text]
holesOf parts = [name | HolePart name <- parts]


usedHoleNames :: MessageBody -> [Text]
usedHoleNames = \case
    TextBody parts -> holesOf parts
    PluralBody param forms ->
        param : concatMap holesOf (Map.elems forms)
    SelectBody param forms ->
        param : concatMap holesOf (Map.elems forms)
    FallbackBody _ -> []


{- | Split message text into literal and placeholder parts.
@{{@ and @}}@ are literal braces.
-}
parseParts :: Text -> Either Text [Part]
parseParts = go [] []
    where
        go parts litRev txt
            | T.null txt = Right (reverse (flush parts litRev))
            | otherwise =
                let
                    (chunk, rest) = T.break (\c -> c == '{' || c == '}') txt
                in
                    if T.null chunk
                        then brace parts litRev rest
                        else go parts (chunk : litRev) rest
        flush parts litRev = case litRev of
            [] -> parts
            [single] -> LitPart single : parts
            _ -> LitPart (T.concat (reverse litRev)) : parts
        brace parts litRev txt = case T.uncons txt of
            Just ('{', rest)
                | Just ('{', rest') <- T.uncons rest ->
                    go parts ("{" : litRev) rest'
                | otherwise -> case T.breakOn "}" rest of
                    (name, closing)
                        | T.null closing ->
                            Left "unmatched '{'; write '{{' for a literal brace"
                        | not (isValidParamName name) ->
                            Left
                                ( "invalid placeholder {"
                                    <> name
                                    <> "}; placeholders look like {name}"
                                )
                        | otherwise ->
                            go
                                (HolePart name : flush parts litRev)
                                []
                                (T.drop 1 closing)
            Just ('}', rest)
                | Just ('}', rest') <- T.uncons rest ->
                    go parts ("}" : litRev) rest'
                | otherwise -> Left "unmatched '}'; write '}}' for a literal brace"
            _ -> Right (reverse (flush parts litRev))


-- | Keys must convert to Haskell identifiers.
isValidKey :: Text -> Bool
isValidKey key = case T.uncons key of
    Just (first, rest) ->
        isAlpha first && T.all (\c -> isAlphaNum c || c == '-' || c == '_') rest
    Nothing -> False


-- | Parameter names become function argument names.
isValidParamName :: Text -> Bool
isValidParamName name = case T.uncons name of
    Just (first, rest) ->
        (isLower first || first == '_')
            && T.all (\c -> isAlphaNum c || c == '_' || c == '\'') rest
            && name `Set.notMember` haskellKeywords
    Nothing -> False


haskellKeywords :: Set Text
haskellKeywords =
    Set.fromList
        [ "case"
        , "class"
        , "data"
        , "default"
        , "deriving"
        , "do"
        , "else"
        , "foreign"
        , "if"
        , "import"
        , "in"
        , "infix"
        , "infixl"
        , "infixr"
        , "instance"
        , "let"
        , "module"
        , "newtype"
        , "of"
        , "then"
        , "type"
        , "where"
        , "_"
        ]


{- | The generated function name for a namespace path:
camelCase, with Haskell keywords escaped by a trailing prime.
-}
functionNameFor :: [Text] -> Text
functionNameFor path =
    let
        segments = concatMap splitKey path
        name = case segments of
            [] -> ""
            (first : rest) ->
                lowerFirst first <> T.concat (map upperFirst rest)
    in
        if name `Set.member` haskellKeywords
            then name <> "'"
            else name
    where
        splitKey = filter (not . T.null) . T.split (\c -> c == '-' || c == '_')
        lowerFirst t = case T.uncons t of
            Just (c, rest) -> T.cons (toLower c) rest
            Nothing -> t
        upperFirst t = case T.uncons t of
            Just (c, rest) -> T.cons (toUpper c) rest
            Nothing -> t


{- | A custom parameter type must be a (possibly qualified) Haskell
type name: dot-separated segments, each starting with an uppercase
letter. Anything else is rejected here rather than becoming an
unresolvable or surprising name in generated code.
-}
isValidCustomType :: Text -> Bool
isValidCustomType name =
    not (T.null name) && all isTypeSegment (T.splitOn "." name)
    where
        isTypeSegment segment = case T.uncons segment of
            Just (first, rest) ->
                first >= 'A'
                    && first <= 'Z'
                    && T.all
                        (\c -> isAlphaNum c || c == '_' || c == '\'')
                        rest
            Nothing -> False
