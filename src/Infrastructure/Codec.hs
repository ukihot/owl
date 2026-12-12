{-# LANGUAGE DefaultSignatures #-}

{- | Tx の body の JSON 形式（設計書 9.2.3・9.3.1・9.7）。

ドメインの型は Generic だけを導出し、JSON の形はこのモジュールだけが決める（ドメインは aeson に依存しない）。
すべてのインスタンスをクラスと同じモジュールに置くので、orphan instance は生じない。

構成子の形：

* 引数のない構成子は文字列（@"Draft"@）
* レコードは @{"tag": 構成子, フィールド…}@（@Nothing@ のフィールドは null）
* 位置引数は @{"tag": 構成子, "contents": 値}@（引数が 2 つ以上なら配列）
* 型名と同じ名前の構成子が値を一つだけ包む型（@PeriodId@ など）は、包んだ値そのもの

スマートコンストラクタを持つ値オブジェクトは、復号でも同じ検証を通す（壊れたファイルから不正な値を作らない）。
-}
module Infrastructure.Codec
    ( Stored (..)
    , parseStored
    , TxBody (..)
    , encodeTxBody
    , decodeTxBody
    , decodeDevelopmentTx
    , recordMigration
    , version
    , canonicalJson
    , txFormat
    , eventVersion
    )
where

import Control.Monad (unless, when)
import Data.Aeson (Value (..), object, (.:), (.=))
import Data.Aeson.RFC8785 (encodeCanonical)
import Data.Aeson.Types (JSONPathElement (Key), Parser, parseEither, (<?>))
import Data.Foldable (toList)
import Data.Kind (Type)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Ratio (denominator, numerator, (%))
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)
import GHC.Generics

import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Book (TxHeader (..), TxLink (..))
import Domain.Event (DomainEvent)
import Domain.Shared.Change (ChangeCategory)
import Domain.Shared.DateRange (DateRange, mkDateRange, rangeEnd, rangeStart)
import Domain.Shared.Digest
    ( Digest
    , KnownPurpose
    , TxDigest
    , digestAlgorithm
    , digestHex
    , parseDigest
    )
import Domain.Shared.Id (Id (..), Kind (KTx), PolicyId, mkPolicyId)
import Domain.Shared.Money (Money, Positive, mkPositive, toMoney)
import Domain.Shared.Reason (Reason, mkReason, reasonToText)

import Domain.Assessment qualified as Assessment
import Domain.Asset qualified as Asset
import Domain.Book.Account qualified as Account
import Domain.Book.Settings qualified as Settings
import Domain.Clearing.Clearing qualified as Clearing
import Domain.Closing qualified as Closing
import Domain.Contract qualified as Contract
import Domain.Counterparty qualified as Counterparty
import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ingestion qualified as Ingestion
import Domain.Ledger.JournalEntry qualified as Journal
import Domain.LegalRule qualified as LegalRule
import Domain.Office qualified as Office
import Domain.Period.FiscalYear qualified as Period
import Domain.Policy qualified as Policy
import Domain.Preservation qualified as Preservation
import Domain.Reconciliation qualified as Reconciliation
import Domain.Redaction qualified as Redaction
import Domain.Reporting qualified as Reporting
import Domain.Shared.Actor qualified as Actor
import Domain.Shared.Check qualified as Check
import Domain.Shared.Id qualified as Id
import Domain.Shared.Money qualified as Money
import Domain.Shared.Ref qualified as Ref
import Domain.Storage qualified as Storage
import Domain.Tax qualified as Tax
import Domain.Taxpayer qualified as Taxpayer


-- | 保存できる値。既定の実装は Generic による（上の「構成子の形」）。
class Stored a where
    toStored :: a -> Value
    default toStored :: (GStored (Rep a), Generic a) => a -> Value
    toStored = gToStored . from
    fromStored :: Value -> Parser a
    default fromStored :: (GStored (Rep a), Generic a) => Value -> Parser a
    fromStored = fmap to . gFromStored


parseStored :: Stored a => Value -> Either String a
parseStored = parseEither fromStored


-- * Tx


-- | Tx の body の形式（9.3.1・9.7）。2：Canonical Store（親を Tx ID と 'TxDigest' の組で参照する）。
txFormat :: Int
txFormat = 2


eventVersion :: Int
eventVersion = 1


-- | 保存した Tx の body：ヘッダ・作成した端末・親の 'TxDigest'・イベント。
data TxBody = TxBody
    { bodyHeader :: TxHeader
    , bodyPeer :: UUID
    , bodyParents :: Map (Id 'KTx) TxDigest
    , bodyEvents :: [DomainEvent]
    , bodyMigratedFrom :: Maybe TxDigest
    }
    deriving stock (Eq, Show)


-- | Tx の body を作る。親の 'TxDigest' は @digestOf@ で引く。引けない親があれば、その ID を返す（作らない）。
encodeTxBody
    :: (Id 'KTx -> Maybe TxDigest) -> UUID -> TxHeader -> [DomainEvent] -> Either (Id 'KTx) Value
encodeTxBody digestOf peer header events = do
    link <- linkValue (txLink header)
    pure
        ( object
            [ "format" .= txFormat
            , "repository" .= toStored (txBook header)
            , "tx" .= toStored (txId header)
            , "link" .= link
            , "peer" .= toStored peer
            , "epoch" .= (1 :: Int)
            , "actor" .= toStored (txActor header)
            , "recordedAt" .= toStored (txRecordedAt header)
            , "events" .= map versioned events
            ]
        )
    where
        ref p = maybe (Left p) (\d -> Right (object ["tx" .= toStored p, "digest" .= toStored d])) (digestOf p)
        linkValue = \case
            Genesis -> Right (object ["genesis" .= True])
            Follows p -> (\r -> object ["follows" .= r]) <$> ref p
            Merges parents order -> (\rs -> object ["merges" .= rs, "order" .= toStored order]) <$> traverse ref (toList parents)
        versioned event = case toStored event of
            Object o -> Object (KeyMap.insert "v" (Aeson.toJSON eventVersion) o)
            other -> other


-- | 新しすぎる形式・版、未知のイベント、壊れた値は拒否する（OWL の更新またはバックアップからの復元を案内する）。
decodeTxBody :: Value -> Either String TxBody
decodeTxBody = parseEither $ Aeson.withObject "Tx" \o -> do
    version "Tx の形式" txFormat =<< o .: "format"
    (link, parents) <- o .: "link" >>= linkOf
    header <-
        TxHeader
            <$> field o "repository"
            <*> field o "tx"
            <*> pure link
            <*> field o "actor"
            <*> field o "recordedAt"
    peer <- field o "peer"
    version "Membership Epoch" 1 =<< o .: "epoch"
    events <- o .: "events" >>= traverse eventOf
    origin <- traverse parseOrigin (KeyMap.lookup "migratedFrom" o)
    pure (TxBody header peer (Map.fromList parents) events origin)
    where
        parseOrigin = Aeson.withObject "MigratedFrom" \o -> do
            version "移行元の形式" 1 =<< o .: "format"
            field o "digest"
        field o k = o .: k >>= fromStored
        refOf = Aeson.withObject "parent" \o -> (,) <$> field o "tx" <*> field o "digest"
        linkOf = Aeson.withObject "link" \o ->
            case (KeyMap.lookup "genesis" o, KeyMap.lookup "follows" o, KeyMap.lookup "merges" o) of
                (Just (Bool True), Nothing, Nothing) -> pure (Genesis, [])
                (Nothing, Just p, Nothing) -> (\r -> (Follows (fst r), [r])) <$> refOf p
                (Nothing, Nothing, Just ps) -> do
                    refs <- fromStoredList ps
                    order <- field o "order"
                    parents <- maybe (fail "merges が空") pure (nonEmpty (map fst refs))
                    pure (Merges parents order, refs)
                _ -> fail "link は genesis・follows・merges のどれか一つ"
        fromStoredList = Aeson.withArray "merges" (traverse refOf . toList)
        eventOf = Aeson.withObject "event" \o -> do
            version "イベントの版" eventVersion =<< o .: "v"
            fromStored (Object (KeyMap.delete "v" o))


-- | 移行専用。開発形式の親参照と数値の金額を読み取る。
decodeDevelopmentTx :: LBS.ByteString -> Either String (TxHeader, [DomainEvent])
decodeDevelopmentTx bytes = Aeson.eitherDecode bytes >>= parseEither (Aeson.withObject "Tx" parse)
    where
        parse o = do
            version "Tx の形式" 1 =<< o .: "format"
            header <-
                TxHeader
                    <$> field o "book"
                    <*> field o "tx"
                    <*> (o .: "link" >>= link)
                    <*> field o "actor"
                    <*> field o "recordedAt"
            events <- o .: "events" >>= traverse event
            pure (header, events)
        field o key = o .: key >>= fromStored
        link = Aeson.withObject "link" \o ->
            case (KeyMap.lookup "genesis" o, KeyMap.lookup "follows" o, KeyMap.lookup "merges" o) of
                (Just (Bool True), Nothing, Nothing) -> pure Genesis
                (Nothing, Just p, Nothing) -> Follows <$> fromStored p
                (Nothing, Nothing, Just ps) -> Merges <$> fromStored ps <*> field o "order"
                _ -> fail "移行元の親参照が不正"
        event = Aeson.withObject "event" \o -> do
            version "イベントの版" eventVersion =<< o .: "v"
            fromStored (convertMoney (Object (KeyMap.delete "v" o)))
        convertMoney = \case
            Object o
                | Just (String "Money") <- KeyMap.lookup "tag" o ->
                    Object (KeyMap.mapWithKey (\key value -> if key == "minor" then convertMinor value else value) o)
            Object o -> Object (fmap convertMoney o)
            Array xs -> Array (fmap convertMoney xs)
            v -> v
        convertMinor v = case Aeson.fromJSON v of
            Aeson.Success (n :: Integer) -> String (T.show n)
            Aeson.Error _ -> v


recordMigration :: Maybe TxDigest -> Value -> Value
recordMigration (Just digest) (Object o) =
    Object
        (KeyMap.insert "migratedFrom" (object ["format" .= (1 :: Int), "digest" .= toStored digest]) o)
recordMigration _ body = body


-- | 版の確認：新しすぎれば OWL の更新を案内し、それ以外の違う版は拒否する（DR-043）。
version :: String -> Int -> Int -> Parser ()
version what supported v = do
    when (v > supported) (fail (what <> " " <> show v <> " はこの OWL より新しい。OWL を更新すること"))
    unless (v == supported) (fail ("未知の" <> what <> " " <> show v))


-- | RFC 8785 に従った正規化 JSON（9.2.3）。
canonicalJson :: Value -> LBS.ByteString
canonicalJson = encodeCanonical


-- * Generic による既定の形


-- | 構成子の名前・引数の数・レコードかどうか（復号の形を静的に決める）。
data Shape = Shape Text Int Bool


shapeName :: Shape -> Text
shapeName (Shape name _ _) = name


-- | 'datatypeName'・'conName'・'selName' に渡す、値を持たない証人。
data At (m :: Meta) (f :: Type -> Type) a = At


class GStored f where
    gToStored :: f p -> Value
    gFromStored :: Value -> Parser (f p)


instance (Datatype d, GSum f) => GStored (D1 d f) where
    gToStored (M1 x) = case (wrapper, gEncode x) of
        (True, (_, [(_, v)])) -> v
        (_, (name, [])) -> String name
        (_, (name, fields))
            | all (not . null . fst) fields ->
                Object (KeyMap.fromList (("tag", String name) : [(Key.fromString k, v) | (k, v) <- fields]))
            | otherwise -> object ["tag" .= name, "contents" .= contents (map snd fields)]
        where
            wrapper = isWrapper (datatypeName (At :: At d f ())) (gShapes (At :: At d f ()))
            contents = \case
                [v] -> v
                vs -> Aeson.toJSON vs
    gFromStored v
        | isWrapper typeName shapes =
            M1 <$> decodeWith shapes (Fields KeyMap.empty [v]) (shapeName <$> single shapes)
        | otherwise =
            M1 <$> case v of
                String name -> decodeWith shapes (Fields KeyMap.empty []) (Just name)
                Object o -> case KeyMap.lookup "tag" o of
                    Just (String name) -> do
                        positional <- case (find ((== name) . shapeName) shapes, KeyMap.lookup "contents" o) of
                            (Just (Shape _ 1 False), Just c) -> pure [c]
                            (Just (Shape _ n False), Just (Array cs)) | n > 1 -> pure (toList cs)
                            (Just (Shape _ n False), _) | n > 0 -> fail ("contents が不正：" <> T.unpack name)
                            _ -> pure []
                        decodeWith shapes (Fields o positional) (Just name)
                    _ -> fail ("tag がない：" <> typeName)
                _ -> fail ("構成子を表す文字列またはオブジェクトでない：" <> typeName)
        where
            typeName = datatypeName (At :: At d f ())
            shapes = gShapes (At :: At d f ())
            single = \case
                [s] -> Just s
                _ -> Nothing
            decodeWith known fields = \case
                Just name
                    | Just parser <- gDecode name fields -> parser
                    | otherwise -> fail ("未知の構成子 " <> T.unpack name <> "（" <> typeName <> "）。OWL を更新すること")
                Nothing -> fail ("構成子がない：" <> typeName <> show (map shapeName known))


-- | 型名と同じ名前の構成子が、名前のない値を一つだけ包む。
isWrapper :: String -> [Shape] -> Bool
isWrapper typeName = \case
    [Shape name 1 False] -> T.unpack name == typeName
    _ -> False


data Fields = Fields (KeyMap.KeyMap Value) [Value]


class GSum f where
    gShapes :: At d f () -> [Shape]
    gEncode :: f p -> (Text, [(String, Value)])
    gDecode :: Text -> Fields -> Maybe (Parser (f p))


instance (GSum f, GSum g) => GSum (f :+: g) where
    gShapes _ = gShapes (At :: At d f ()) <> gShapes (At :: At d g ())
    gEncode = \case
        L1 x -> gEncode x
        R1 x -> gEncode x
    gDecode name fields = (fmap L1 <$> gDecode name fields) `orElse` (fmap R1 <$> gDecode name fields)
        where
            orElse (Just a) _ = Just a
            orElse Nothing b = b


instance (Constructor c, GFields f) => GSum (C1 c f) where
    gShapes _ = [Shape name (gArity (At :: At c f ())) (conIsRecord (At :: At c f ()))]
        where
            name = T.pack (conName (At :: At c f ()))
    gEncode (M1 x) = (T.pack (conName (At :: At c f ())), gFieldsTo x)
    gDecode name (Fields o positional)
        | name == T.pack (conName (At :: At c f ())) = Just do
            (x, rest) <- gFieldsFrom o positional
            unless (null rest) (fail ("引数が多すぎる：" <> T.unpack name))
            pure (M1 x)
        | otherwise = Nothing


class GFields f where
    gArity :: At m f () -> Int
    gFieldsTo :: f p -> [(String, Value)]
    gFieldsFrom :: KeyMap.KeyMap Value -> [Value] -> Parser (f p, [Value])


instance GFields U1 where
    gArity _ = 0
    gFieldsTo _ = []
    gFieldsFrom _ vs = pure (U1, vs)


instance (GFields f, GFields g) => GFields (f :*: g) where
    gArity _ = gArity (At :: At m f ()) + gArity (At :: At m g ())
    gFieldsTo (x :*: y) = gFieldsTo x <> gFieldsTo y
    gFieldsFrom o vs = do
        (x, rest) <- gFieldsFrom o vs
        (y, rest') <- gFieldsFrom o rest
        pure (x :*: y, rest')


instance (Selector s, Stored a) => GFields (S1 s (K1 i a)) where
    gArity _ = 1
    gFieldsTo (M1 (K1 x)) = [(selName (At :: At s (K1 i a) ()), toStored x)]
    gFieldsFrom o vs = case selName (At :: At s (K1 i a) ()) of
        "" -> case vs of
            v : rest -> (,rest) . M1 . K1 <$> fromStored v
            [] -> fail "引数が足りない"
        name -> do
            -- ないフィールドは null として読む（Maybe なら Nothing）
            x <-
                fromStored (fromMaybe Null (KeyMap.lookup (Key.fromString name) o)) <?> Key (Key.fromString name)
            pure (M1 (K1 x), vs)


-- * 基本の型


instance Stored Text where
    toStored = Aeson.toJSON
    fromStored = Aeson.parseJSON


instance Stored Int where
    toStored = Aeson.toJSON
    fromStored = Aeson.parseJSON


instance Stored Integer where
    toStored = Aeson.toJSON
    fromStored = Aeson.parseJSON


instance Stored Bool where
    toStored = Aeson.toJSON
    fromStored = Aeson.parseJSON


instance Stored Day where
    toStored = Aeson.toJSON
    fromStored = Aeson.parseJSON


instance Stored UTCTime where
    toStored = Aeson.toJSON
    fromStored = Aeson.parseJSON


instance Stored UUID where
    toStored = String . UUID.toText
    fromStored = Aeson.withText "UUID" \t -> maybe (fail ("UUID でない：" <> T.unpack t)) pure (UUID.fromText t)


instance Stored Rational where
    toStored r = object ["numerator" .= numerator r, "denominator" .= denominator r]
    fromStored = Aeson.withObject "Rational" \o -> do
        d <- o .: "denominator"
        when (d <= 0) (fail "分母は正")
        (% d) <$> o .: "numerator"


instance Stored a => Stored (Maybe a) where
    toStored = maybe Null toStored
    fromStored = \case
        Null -> pure Nothing
        v -> Just <$> fromStored v


instance Stored a => Stored [a] where
    toStored = Aeson.toJSON . map toStored
    fromStored = Aeson.withArray "list" (traverse fromStored . toList)


instance Stored a => Stored (NonEmpty a) where
    toStored = toStored . toList
    fromStored v = fromStored v >>= maybe (fail "空でない配列") pure . nonEmpty


instance (Stored a, Stored b) => Stored (a, b) where
    toStored (a, b) = Aeson.toJSON [toStored a, toStored b]
    fromStored = Aeson.withArray "pair" \vs -> case toList vs of
        [a, b] -> (,) <$> fromStored a <*> fromStored b
        _ -> fail "要素が 2 つの配列"


instance (Ord k, Stored k, Stored v) => Stored (Map k v) where
    toStored = toStored . Map.toAscList
    fromStored v = Map.fromList <$> fromStored v


instance (Ord a, Stored a) => Stored (Set a) where
    toStored = toStored . Set.toAscList
    fromStored v = Set.fromList <$> fromStored v


-- * 検証付きの値オブジェクト


instance Stored (Id k) where
    toStored (Id u) = toStored u
    fromStored v = Id <$> fromStored v


instance Stored Positive where
    toStored = toStored . toMoney
    fromStored v = fromStored v >>= either (fail . ("正の金額でない：" <>) . show) pure . mkPositive


instance Stored Reason where
    toStored = toStored . reasonToText
    fromStored v = fromStored v >>= either (fail . ("理由が不正：" <>) . show) pure . mkReason


-- | @{"alg": アルゴリズム ID, "value": 16 進}@。読めない ID・用途の違う ID は拒否する（DR-052, CR5）。
instance KnownPurpose p => Stored (Digest p) where
    toStored d = object ["alg" .= digestAlgorithm d, "value" .= digestHex d]
    fromStored = Aeson.withObject "digest" \o -> do
        algorithm <- o .: "alg"
        hex <- o .: "value"
        maybe (fail ("読めないハッシュ：" <> T.unpack algorithm)) pure (parseDigest algorithm hex)


instance Stored PolicyId where
    toStored = gToStored . from
    fromStored v = fromStored v >>= maybe (fail "方針 ID でない") pure . mkPolicyId


instance Stored DateRange where
    toStored r = toStored (rangeStart r, rangeEnd r)
    fromStored v = fromStored v >>= maybe (fail "期間の開始が終了より後") pure . uncurry mkDateRange


instance Stored Char where
    toStored c = String (T.singleton c)
    fromStored = Aeson.withText "Char" \t -> case T.unpack t of
        [c] -> pure c
        _ -> fail "1 文字の文字列"


instance (Stored a, Stored b) => Stored (Either a b)


-- 規則の識別子と版は、読むときにも作るときと同じ検査を通す
instance Stored LegalRule.RuleId where
    toStored = toStored . LegalRule.ruleIdText
    fromStored v = fromStored v >>= maybe (fail "規則の識別子でない") pure . LegalRule.mkRuleId


instance Stored LegalRule.RuleVersion where
    toStored = toStored . LegalRule.ruleVersionNumber
    fromStored v = fromStored v >>= maybe (fail "規則の版でない") pure . LegalRule.mkRuleVersion


-- 課税期間の識別子と保存先の識別情報は、読むときにも作るときと同じ検査を通す（識別情報に認証情報を通さない。ST1）
instance Stored Taxpayer.TaxPeriodId where
    toStored = toStored . Taxpayer.taxPeriodText
    fromStored v = fromStored v >>= maybe (fail "課税期間の識別子でない") pure . Taxpayer.mkTaxPeriodId


instance Stored Storage.StorageIdentity where
    toStored = toStored . Storage.storageIdentityText
    fromStored v = fromStored v >>= maybe (fail "保存先の識別情報でない") pure . Storage.mkStorageIdentity


instance Stored LegalRule.RuleSetVersion where
    toStored = gToStored . from
    fromStored v = fromStored v >>= maybe (fail "規則の組の版でない") pure . LegalRule.mkRuleSetVersion


-- * 帳簿の型（Generic による既定の形）


instance Stored Account.Account


instance Stored Account.AccountEvent


instance Stored Account.Subaccount


instance Stored Account.SubaccountRequirement


instance Stored Account.AccountStatus


instance Stored Account.AccountType


instance Stored Account.Side


instance Stored Actor.Actor


instance Stored Asset.AssetAccounts


instance Stored Assessment.AssessmentEvent


instance Stored Assessment.Assessment


instance Stored Assessment.AssessmentContent


instance Stored Assessment.AssessmentStatus


instance Stored Assessment.ReportStage


instance Stored Assessment.AffectedPeriod


instance Stored Assessment.Materiality


instance Stored Assessment.Answer


instance Stored Assessment.ErrorConclusion


instance Stored Assessment.Measure


instance Stored Assessment.QualitativeFactor


instance Stored Assessment.FactorKind


instance Stored Asset.AssetEvent


instance Stored Asset.AssetValuation


instance Stored Asset.Disposal


instance Stored Asset.EconomicResource


instance Stored Asset.EstimateInput


instance Stored Asset.EstimateVersion


instance Stored Asset.ResourceInput


instance Stored Check.CheckResult


instance Stored Check.CheckStatus


instance Stored Check.Finding


instance Stored Clearing.Allocation


instance Stored Clearing.Clearing


instance Stored Clearing.ClearingEvent


instance Stored Clearing.ClearingStatus


instance Stored Closing.Ack


instance Stored Closing.CloseStatus


instance Stored Closing.CloseTarget


instance Stored Closing.ClosingEvent


instance Stored Closing.PeriodClose


instance Stored Decision.AccountingDecision


instance Stored Decision.Amends


instance Stored Decision.Calculation


instance Stored Decision.DecisionEvent


instance Stored Decision.DecisionInput


instance Stored Decision.PeriodEffect


instance Stored Decision.DecisionKind


instance Stored Decision.DecisionStatus


instance Stored Decision.EstimateBasis


instance Stored Decision.Outcome


instance Stored DomainEvent


instance Stored Evidence.Evidence


instance Stored Evidence.EvidenceEvent


instance Stored Evidence.EvidenceInput


instance Stored Evidence.DocumentKind


instance Stored Evidence.AcquisitionMethod


instance Stored Evidence.Acquisition


instance Stored Evidence.OriginalArtifact


instance Stored Evidence.DocumentFields


instance Stored Evidence.EvidenceLink


instance Stored Evidence.EvidenceStatus


instance Stored Evidence.EvidenceWaiver


instance Stored Evidence.LinkStatus


instance Stored Evidence.WaiverKind


instance Stored Evidence.WaiverStatus


instance Stored LegalRule.Applicability


instance Stored LegalRule.Condition


instance Stored LegalRule.EffectivePeriod


instance Stored LegalRule.EvaluatorVersion


instance Stored LegalRule.LegalRule


instance Stored LegalRule.LegalRuleEvent


instance Stored LegalRule.LegalRuleRef


instance Stored LegalRule.ReviewStatus


instance Stored LegalRule.RuleException


instance Stored LegalRule.RuleSet


instance Stored LegalRule.RuleValue


instance Stored LegalRule.Source


instance Stored LegalRule.TaxpayerType


instance Stored Fact.BusinessEvent


instance Stored Fact.FactContent


instance Stored Fact.FactDates


instance Stored Fact.FactEvent


instance Stored Fact.FactKind


instance Stored Fact.FactLink


instance Stored Fact.FactLinkStatus


instance Stored Fact.FactOrigin


instance Stored Fact.FactRelationKind


instance Stored Fact.FactStatus


instance Stored Fact.KnownOn


instance Stored Fact.RevisionKind


instance Stored Fact.Revision


instance Stored Id.PolicyRef


instance Stored ChangeCategory


instance Stored Ingestion.AmountColumns


instance Stored Ingestion.AmountFormat


instance Stored Ingestion.Column


instance Stored Ingestion.Coverage


instance Stored Ingestion.DateFormat


instance Stored Ingestion.DuplicateBasis


instance Stored Ingestion.Encoding


instance Stored Ingestion.ImportBatch


instance Stored Ingestion.ImportResult


instance Stored Ingestion.IngestionEvent


instance Stored Ingestion.NegativeFormat


instance Stored Ingestion.NormalizedRow


instance Stored Ingestion.Observation


instance Stored Ingestion.ProfileInput


instance Stored Ingestion.ProfileRef


instance Stored Ingestion.Resolution


instance Stored Ingestion.RowError


instance Stored Ingestion.RowIssue


instance Stored Journal.EntryKind


instance Stored Journal.EntryStatus


instance Stored Journal.JournalEntry


instance Stored Journal.JournalEvent


instance Stored Journal.JournalLine


instance Stored Journal.LineId


instance Stored Journal.LineInput


instance Stored Journal.Origin


instance Stored Journal.PostingKey


instance Stored Money where
    toStored (Money.Money currency minor) =
        object
            ["tag" .= String "Money", "currency" .= toStored currency, "minor" .= T.show minor]
    fromStored = Aeson.withObject "Money" \o -> do
        tag <- o .: "tag"
        unless (tag == ("Money" :: Text)) (fail "Money のタグが不正")
        currency <- o .: "currency" >>= fromStored
        text <- o .: "minor"
        case reads (T.unpack text) of
            [(minor, "")] | T.show minor == text -> pure (Money.Money currency minor)
            _ -> fail "金額の 10 進表記が不正"


instance Stored Money.Currency


instance Stored Money.RoundingMethod


instance Stored Money.RoundingResult


instance Stored Period.FiscalYear


instance Stored Period.FiscalYearId


instance Stored Period.Period


instance Stored Period.PeriodEvent


instance Stored Period.PeriodId


instance Stored Policy.DepreciationDefaults


instance Stored Policy.DepreciationMethod


instance Stored Policy.DepreciationStart


instance Stored Policy.EvidenceRule


instance Stored Policy.MeasurementBasis


instance Stored Policy.PolicyTransition


instance Stored Policy.PolicyContent


instance Stored Policy.PolicyEvent


instance Stored Policy.PolicyVersion


instance Stored Policy.StandardRef


instance Stored Policy.Treatment


instance Stored Reconciliation.DifferenceKind


instance Stored Reconciliation.Justification


instance Stored Reconciliation.ManualBalance


instance Stored Reconciliation.Pair


instance Stored Reconciliation.PairBasis


instance Stored Reconciliation.RecResult


instance Stored Reconciliation.Reconciliation


instance Stored Reconciliation.ReconciliationEvent


instance Stored Reconciliation.ReconciliationStatus


instance Stored Ref.EntityRef


instance Stored Reporting.Figure


instance Stored Reporting.FinalizedReport


instance Stored Reporting.ReportBasis


instance Stored Reporting.IssueChannel


instance Stored Reporting.Issuance


instance Stored Reporting.ReportEdition


instance Stored Reporting.ReportLineage


instance Stored Reporting.ReportEvent


instance Stored Reporting.ReportKind


instance Stored Reporting.ReportRange


instance Stored Reporting.ReportSpec


instance Stored Reporting.ReportStatus


instance Stored Reporting.Statement


instance Stored Settings.Book


instance Stored Settings.BookEvent


instance Stored Settings.BookInput


instance Stored Settings.BookSetting


instance Stored Settings.Entity


instance Stored Settings.EntityKind


instance Stored Office.OfficeAddress


instance Stored Office.OfficeInput


instance Stored Office.OfficeEvent


instance Stored Counterparty.InvoiceRegistrationNumber where
    toStored = toStored . Counterparty.registrationNumberText
    fromStored v =
        fromStored v
            >>= maybe (fail "適格請求書発行事業者の登録番号の形式でない") pure . Counterparty.mkInvoiceRegistrationNumber


instance Stored Counterparty.CounterpartyRole


instance Stored Counterparty.CounterpartyInput


instance Stored Counterparty.CounterpartyEvent


instance Stored Contract.ContractKind


instance Stored Contract.BillingCycle


instance Stored Contract.PaymentTerms


instance Stored Contract.RenewalTerms


instance Stored Contract.ContractInput


instance Stored Contract.ContractEvent


-- * 納税者・法定保存・保存先・税務・例外的な削除


instance Stored LegalRule.RuleGap


instance Stored LegalRule.StartRule


instance Stored LegalRule.PeriodBasis


instance Stored Taxpayer.Jurisdiction


instance Stored Taxpayer.TaxpayerInput


instance Stored Taxpayer.Filing


instance Stored Taxpayer.ConsumptionTaxStatus


instance Stored Taxpayer.InvoiceRegistration


instance Stored Taxpayer.PeriodProfile


instance Stored Taxpayer.ConsumptionTaxMethod


instance Stored Taxpayer.Unmet


instance Stored Taxpayer.Unresolved


instance Stored Taxpayer.MethodEligibility


instance Stored Taxpayer.MethodSelection


instance Stored Taxpayer.TaxPeriodMethod


instance Stored Taxpayer.TaxpayerEvent


instance Stored Storage.ProviderType


instance Stored Storage.StorageOperation


instance Stored Storage.RetentionFeatureKind


instance Stored Storage.FeatureCheck


instance Stored Storage.RetentionFeature


instance Stored Storage.StorageInput


instance Stored Storage.SealedLocator


instance Stored Storage.LocationInput


instance Stored Storage.Availability


instance Stored Storage.VerificationKind


instance Stored Storage.FailureReason


instance Stored Storage.VerificationResult


instance Stored Storage.Verification


instance Stored Storage.StorageEvent


instance Stored Preservation.DocumentCategory


instance Stored Preservation.RetentionInput


instance Stored Preservation.RetentionComponent


instance Stored Preservation.RetentionGap


instance Stored Preservation.RetentionResult


instance Stored Preservation.PreservationProfile


instance Stored Preservation.ClassificationBasis


instance Stored Preservation.Classification


instance Stored Preservation.ObligationInput


instance Stored Preservation.RetentionRecord


instance Stored Preservation.ObligationStatus


instance Stored Preservation.PreservationObligation


instance Stored Preservation.TamperMeasure


instance Stored Preservation.MeasureKind


instance Stored Preservation.PreservationRecord


instance Stored Preservation.SearchArrangement


instance Stored Preservation.PracticeDeclaration


instance Stored Preservation.LocationFact


instance Stored Preservation.Requirement


instance Stored Preservation.Problem


instance Stored Preservation.Finding


instance Stored Preservation.ComplianceResult


instance Stored Preservation.ComplianceAssessment


instance Stored Preservation.PreservationEvent


instance Stored Tax.TaxCategory


instance Stored Tax.DeductionEligibility


instance Stored Tax.TaxBasis


instance Stored Tax.TaxAssessmentInput


instance Stored Tax.TaxAssessmentStatus


instance Stored Tax.TaxAssessment


instance Stored Tax.TaxEvent


instance Stored Redaction.RedactionEvent
