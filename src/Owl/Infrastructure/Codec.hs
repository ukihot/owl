{-# LANGUAGE DefaultSignatures #-}

{- | Tx の JSON 形式（設計書 9.2.3・9.7）。

ドメインの型は Generic だけを導出し、JSON の形はこのモジュールだけが決める（ドメインは aeson に依存しない）。
すべてのインスタンスをクラスと同じモジュールに置くので、orphan instance は生じない。

構成子の形：

* 引数のない構成子は文字列（@"Draft"@）
* レコードは @{"tag": 構成子, フィールド…}@（@Nothing@ のフィールドは null）
* 位置引数は @{"tag": 構成子, "contents": 値}@（引数が 2 つ以上なら配列）
* 型名と同じ名前の構成子が値を一つだけ包む型（@PeriodId@ など）は、包んだ値そのもの

スマートコンストラクタを持つ値オブジェクトは、復号でも同じ検証を通す（壊れたファイルから不正な値を作らない）。
-}
module Owl.Infrastructure.Codec
    ( Stored (..)
    , parseStored
    , encodeTx
    , decodeTx
    , txFormat
    , eventVersion
    )
where

import Control.Monad (unless, when)
import Data.Aeson (Value (..), object, (.:), (.=))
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
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Owl.Domain.Book (TxHeader (..), TxLink (..))
import Owl.Domain.Event (DomainEvent)
import Owl.Domain.Shared.Change (ChangeCategory)
import Owl.Domain.Shared.ContentHash (ContentHash, parseContentHash)
import Owl.Domain.Shared.DateRange (DateRange, mkDateRange, rangeEnd, rangeStart)
import Owl.Domain.Shared.Id (Id (..), PolicyId, mkPolicyId)
import Owl.Domain.Shared.Money (Money, Positive, mkPositive, toMoney)
import Owl.Domain.Shared.Reason (Reason, mkReason, reasonToText)

import Owl.Domain.Assessment qualified as Assessment
import Owl.Domain.Asset qualified as Asset
import Owl.Domain.Book.Account qualified as Account
import Owl.Domain.Book.Settings qualified as Settings
import Owl.Domain.Clearing.Clearing qualified as Clearing
import Owl.Domain.Closing qualified as Closing
import Owl.Domain.Counterparty qualified as Counterparty
import Owl.Domain.Decision qualified as Decision
import Owl.Domain.Evidence qualified as Evidence
import Owl.Domain.Fact qualified as Fact
import Owl.Domain.Ingestion qualified as Ingestion
import Owl.Domain.Ledger.JournalEntry qualified as Journal
import Owl.Domain.LegalRule qualified as LegalRule
import Owl.Domain.Office qualified as Office
import Owl.Domain.Period.FiscalYear qualified as Period
import Owl.Domain.Policy qualified as Policy
import Owl.Domain.Preservation qualified as Preservation
import Owl.Domain.Reconciliation qualified as Reconciliation
import Owl.Domain.Redaction qualified as Redaction
import Owl.Domain.Reporting qualified as Reporting
import Owl.Domain.Shared.Actor qualified as Actor
import Owl.Domain.Shared.Check qualified as Check
import Owl.Domain.Shared.Id qualified as Id
import Owl.Domain.Shared.Money qualified as Money
import Owl.Domain.Shared.Ref qualified as Ref
import Owl.Domain.Storage qualified as Storage
import Owl.Domain.Tax qualified as Tax
import Owl.Domain.Taxpayer qualified as Taxpayer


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


txFormat :: Int
txFormat = 1


eventVersion :: Int
eventVersion = 1


encodeTx :: TxHeader -> [DomainEvent] -> LBS.ByteString
encodeTx header events =
    render
        ( object
            [ "format" .= txFormat
            , "book" .= toStored (txBook header)
            , "tx" .= toStored (txId header)
            , "link" .= linkValue (txLink header)
            , "actor" .= toStored (txActor header)
            , "recordedAt" .= toStored (txRecordedAt header)
            , "events" .= map versioned events
            ]
        )
    where
        linkValue = \case
            Genesis -> object ["genesis" .= True]
            Follows p -> object ["follows" .= toStored p]
            Merges parents order -> object ["merges" .= toStored parents, "order" .= toStored order]
        versioned event = case toStored event of
            Object o -> Object (KeyMap.insert "v" (Aeson.toJSON eventVersion) o)
            other -> other


-- | 新しすぎる形式・版、未知のイベント、壊れた値は拒否する（OWL の更新またはファイルの復元を案内する）。
decodeTx :: LBS.ByteString -> Either String (TxHeader, [DomainEvent])
decodeTx bytes = do
    value <- Aeson.eitherDecode bytes
    flip parseEither value $ Aeson.withObject "Tx" \o -> do
        version "Tx の形式" txFormat =<< o .: "format"
        header <-
            TxHeader
                <$> field o "book"
                <*> field o "tx"
                <*> (o .: "link" >>= linkOf)
                <*> field o "actor"
                <*> field o "recordedAt"
        events <- o .: "events" >>= traverse eventOf
        pure (header, events)
    where
        field o k = o .: k >>= fromStored
        version :: String -> Int -> Int -> Parser ()
        version what supported v = do
            when (v > supported) (fail (what <> " " <> show v <> " はこの OWL より新しい。OWL を更新すること"))
            unless (v == supported) (fail ("未知の" <> what <> " " <> show v))
        linkOf = Aeson.withObject "link" \o ->
            case (KeyMap.lookup "genesis" o, KeyMap.lookup "follows" o, KeyMap.lookup "merges" o) of
                (Just (Bool True), Nothing, Nothing) -> pure Genesis
                (Nothing, Just p, Nothing) -> Follows <$> fromStored p
                (Nothing, Nothing, Just ps) -> Merges <$> fromStored ps <*> field o "order"
                _ -> fail "link は genesis・follows・merges のどれか一つ"
        eventOf = Aeson.withObject "event" \o -> do
            version "イベントの版" eventVersion =<< o .: "v"
            fromStored (Object (KeyMap.delete "v" o))


-- | キーを辞書順に並べ、4 桁で字下げする（同じ Tx は同じバイト列になる）。
render :: Value -> LBS.ByteString
render value = Builder.toLazyByteString (go 0 value <> "\n")
    where
        go :: Int -> Value -> Builder.Builder
        go depth = \case
            Object o
                | not (KeyMap.null o) ->
                    block
                        depth
                        '{'
                        '}'
                        [scalar (String (Key.toText k)) <> ": " <> go (depth + 1) v | (k, v) <- KeyMap.toAscList o]
            Array a | not (null a) -> block depth '[' ']' (map (go (depth + 1)) (toList a))
            other -> scalar other
        block depth open close items =
            Builder.char7 open
                <> mconcat [sep <> "\n" <> indent (depth + 1) <> item | (sep, item) <- zip ("" : repeat ",") items]
                <> "\n"
                <> indent depth
                <> Builder.char7 close
        indent n = Builder.string7 (replicate (4 * n) ' ')
        scalar = Builder.lazyByteString . Aeson.encode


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


instance Stored ContentHash where
    toStored = gToStored . from
    fromStored v = fromStored v >>= maybe (fail "内容ハッシュでない") pure . parseContentHash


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


instance Stored Money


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
