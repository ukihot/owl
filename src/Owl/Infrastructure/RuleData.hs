{- | 同梱する法令の規則のデータ（設計書 6.19.1、@rules/<jurisdiction>/<rule-id>\@<version>.toml@）の読込。

規則は 1 版 1 ファイルの TOML で、組の版は同じフォルダーの @rule-set.toml@ に書く。
知らない鍵は誤りとして拒否する（書き間違いを黙って無視しない）。割合は 2 進の浮動小数点を通さず、10 進の文字列から正確に読む。
読み込んだ規則は 'mkRuleSet' で検査してから返す（出典・確認日・値の範囲・版の重複）。
-}
module Owl.Infrastructure.RuleData
    ( RuleDataError (..)
    , decodeRule
    , decodeRuleSetVersion
    , loadRuleSet
    , documentKindNames
    , acquisitionMethodNames
    )
where

import Control.Exception (IOException, try)
import Data.Char (isDigit)
import Data.List (sort)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import System.Directory (listDirectory)
import System.FilePath (takeExtension, takeFileName, (</>))
import Toml.Schema
    ( FromValue (..)
    , Matcher
    , ParseTable
    , Value'
    , failAt
    , listOf
    , optKey
    , optKeyOf
    , parseTableFromValue
    , reqKey
    , reqKeyOf
    )

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Toml qualified

import Owl.Domain.Evidence (AcquisitionMethod (..), DocumentKind (..))
import Owl.Domain.LegalRule
    ( Applicability (..)
    , Condition (..)
    , EffectivePeriod (..)
    , EvaluatorVersion (..)
    , LegalRule (..)
    , PeriodBasis (..)
    , ReviewStatus (..)
    , RuleError
    , RuleException (..)
    , RuleId
    , RuleSet
    , RuleSetVersion
    , RuleValue (..)
    , RuleVersion
    , Source (..)
    , StartRule (..)
    , TaxpayerType (..)
    , mkRuleId
    , mkRuleSet
    , mkRuleSetVersion
    , mkRuleVersion
    , ruleIdText
    , ruleVersionNumber
    )
import Owl.Domain.Shared.Money (Currency (..), Money (..))


data RuleDataError
    = RuleDataUnreadable FilePath Text
    | RuleFileInvalid FilePath [String]
    | -- | ファイル名（@<rule-id>\@<version>.toml@）と内容の規則・版が合わない
      RuleFileNameMismatch FilePath RuleId RuleVersion
    | RuleSetInvalid [RuleError]
    deriving stock (Eq, Show)


ruleSetFile :: FilePath
ruleSetFile = "rule-set.toml"


-- | フォルダーの規則を一つの組として読む。
loadRuleSet :: FilePath -> IO (Either RuleDataError RuleSet)
loadRuleSet dir = do
    listed <- try (listDirectory dir)
    case listed of
        Left e -> pure (Left (RuleDataUnreadable dir (T.show (e :: IOException))))
        Right names -> do
            version <- readWith decodeRuleSetVersion (dir </> ruleSetFile)
            rules <-
                traverse readRule [dir </> n | n <- sort names, takeExtension n == ".toml", n /= ruleSetFile]
            pure do
                v <- version
                rs <- sequenceA rules
                either (Left . RuleSetInvalid) Right (mkRuleSet v rs)
    where
        readRule path = do
            decoded <- readWith decodeRule path
            pure do
                rule <- decoded
                if takeFileName path
                    == T.unpack
                        (ruleIdText (ruleId rule) <> "@" <> T.show (ruleVersionNumber (ruleVersion rule)) <> ".toml")
                    then Right rule
                    else Left (RuleFileNameMismatch path (ruleId rule) (ruleVersion rule))
        readWith decoder path = do
            bytes <- try (BS.readFile path)
            pure case bytes of
                Left e -> Left (RuleDataUnreadable path (T.show (e :: IOException)))
                Right b -> case TE.decodeUtf8' b of
                    Left e -> Left (RuleDataUnreadable path (T.show e))
                    Right t -> either (Left . RuleFileInvalid path) Right (decoder t)


decodeRule :: Text -> Either [String] LegalRule
decodeRule = fmap (\(RuleFile r) -> r) . strictly


decodeRuleSetVersion :: Text -> Either [String] RuleSetVersion
decodeRuleSetVersion = fmap (\(SetFile v) -> v) . strictly


-- | 警告（知らない鍵など）も誤りとして扱う。
strictly :: FromValue a => Text -> Either [String] a
strictly t = case Toml.decode t of
    Toml.Failure es -> Left es
    Toml.Success [] a -> Right a
    Toml.Success ws _ -> Left ws


newtype SetFile = SetFile RuleSetVersion


instance FromValue SetFile where
    fromValue = parseTableFromValue (SetFile <$> reqKeyOf "version" (refine "rule set version" mkRuleSetVersion))


newtype RuleFile = RuleFile LegalRule


instance FromValue RuleFile where
    fromValue = parseTableFromValue (RuleFile <$> ruleTable)


ruleTable :: ParseTable l LegalRule
ruleTable =
    LegalRule
        <$> reqKeyOf "id" (refine "rule id" mkRuleId)
        <*> reqKeyOf "version" (refineInt "rule version" mkRuleVersion)
        <*> (maybe (Applicability [] [] []) unApplicability <$> optKey "applies-to")
        <*> (unEffective <$> reqKey "effective")
        <*> (maybe [] (map Condition) <$> optKey "preconditions")
        <*> (unValue <$> reqKey "value")
        <*> (maybe [] (map RuleException) <$> optKey "exceptions")
        <*> (EvaluatorVersion <$> reqKey "evaluator")
        <*> (unSource <$> reqKey "source")
        <*> reqKeyOf
            "review"
            (enum "review" [("draft", Draft), ("primary-source-checked", PrimarySourceChecked)])


newtype ApplicabilityTable = ApplicabilityTable {unApplicability :: Applicability}


instance FromValue ApplicabilityTable where
    fromValue =
        parseTableFromValue $
            fmap ApplicabilityTable $
                Applicability
                    <$> (maybe [] (map unTaxpayer) <$> optKey "taxpayers")
                    <*> namesOf "documents" "document kind" documentKindNames
                    <*> namesOf "acquisitions" "acquisition method" acquisitionMethodNames
        where
            namesOf key what table = fromMaybe [] <$> optKeyOf key (listOf (const (enum what table)))


{- | 規則の対象にできる書類の種類の名前（自由記述の 'OtherBusinessDocument' は規則の対象にしない）。
構成子を足したら、ここにも足す（テストで全構成子との対応を検査する）。
-}
documentKindNames :: [(Text, DocumentKind)]
documentKindNames =
    [ ("invoice", Invoice)
    , ("receipt", Receipt)
    , ("credit-note", CreditNote)
    , ("debit-note", DebitNote)
    , ("delivery-note", DeliveryNote)
    , ("contract", Contract)
    , ("purchase-order", PurchaseOrder)
    , ("bank-statement", BankStatement)
    , ("card-statement", CardStatement)
    , ("payment-notice", PaymentNotice)
    ]


-- | 規則の対象にできる取得経路の名前（自由記述の 'OtherAcquisition' は規則の対象にしない）。
acquisitionMethodNames :: [(Text, AcquisitionMethod)]
acquisitionMethodNames =
    [ ("electronic-transaction", ElectronicTransaction)
    , ("email-attachment", EmailAttachment)
    , ("email-body", EmailBody)
    , ("web-download", WebDownload)
    , ("e-invoice", EInvoice)
    , ("paper-original", PaperOriginal)
    , ("scanned-paper", ScannedPaper)
    , ("manual-import", ManualImport)
    , ("external-system-import", ExternalSystemImport)
    ]


newtype TaxpayerName = TaxpayerName {unTaxpayer :: TaxpayerType}


instance FromValue TaxpayerName where
    fromValue =
        fmap TaxpayerName
            . enum "taxpayer" [("individual", IndividualBusiness), ("corporation", Corporation)]


newtype EffectiveTable = EffectiveTable {unEffective :: EffectivePeriod}


instance FromValue EffectiveTable where
    fromValue =
        parseTableFromValue $
            fmap EffectiveTable $
                EffectivePeriod
                    <$> reqKey "enacted-on"
                    <*> reqKey "applies-from"
                    <*> (optKey "applies-until" :: ParseTable l (Maybe Day))


newtype ValueTable = ValueTable {unValue :: RuleValue}


instance FromValue ValueTable where
    fromValue =
        parseTableFromValue $
            fmap ValueTable $
                reqKey "kind" >>= \case
                    "retention" -> RetentionPeriod <$> (unStart <$> reqKey "start") <*> reqKey "years"
                    "percentage" -> Percentage <$> reqKeyOf "rate" decimal
                    "threshold" -> Threshold . Money JPY <$> reqKey "yen"
                    "amount-cap" -> AmountCap . Money JPY <$> reqKey "yen"
                    "flag" -> Flag <$> reqKey "flag"
                    other -> fail ("unknown value kind " <> T.unpack (other :: Text))


newtype StartTable = StartTable {unStart :: StartRule}


instance FromValue StartTable where
    fromValue =
        parseTableFromValue $
            fmap StartTable $
                reqKey "kind" >>= \case
                    "day-after-in-next-year" -> DayAfterInNextYear <$> reqKey "month" <*> reqKey "day"
                    "months-after-period-end" ->
                        MonthsAfterPeriodEnd
                            <$> reqKeyOf
                                "basis"
                                ( enum
                                    "period basis"
                                    [("business-year", BusinessYear), ("consumption-tax-period", ConsumptionTaxPeriod)]
                                )
                            <*> reqKey "months"
                            <*> reqKey "filing-extension"
                    other -> fail ("unknown start kind " <> T.unpack (other :: Text))


newtype SourceTable = SourceTable {unSource :: Source}


instance FromValue SourceTable where
    fromValue =
        parseTableFromValue $
            fmap SourceTable $
                Source
                    <$> reqKey "authority"
                    <*> reqKey "title"
                    <*> reqKey "url"
                    <*> reqKey "published-on"
                    <*> reqKey "provision"
                    <*> optKey "verified-on"


valueAnnOf :: Value' l -> l
valueAnnOf = Toml.valueAnn


refine :: String -> (Text -> Maybe a) -> Value' l -> Matcher l a
refine what f v = do
    t <- fromValue v
    maybe (failAt (valueAnnOf v) ("invalid " <> what <> ": " <> T.unpack t)) pure (f t)


refineInt :: String -> (Int -> Maybe a) -> Value' l -> Matcher l a
refineInt what f v = do
    n <- fromValue v
    maybe (failAt (valueAnnOf v) ("invalid " <> what <> ": " <> show n)) pure (f n)


enum :: String -> [(Text, a)] -> Value' l -> Matcher l a
enum what table v = do
    t <- fromValue v
    maybe (failAt (valueAnnOf v) ("unknown " <> what <> ": " <> T.unpack t)) pure (lookup t table)


-- | 10 進の文字列（例：@"0.8"@）を正確な有理数として読む。
decimal :: Value' l -> Matcher l Rational
decimal v = do
    t <- fromValue v
    case T.splitOn "." t of
        [whole] | digits whole -> pure (fromInteger (readInteger whole))
        [whole, fraction]
            | digits whole && digits fraction ->
                pure (fromInteger (readInteger (whole <> fraction)) / 10 ^ T.length fraction)
        _ -> failAt (valueAnnOf v) ("invalid decimal: " <> T.unpack t)
    where
        digits s = not (T.null s) && T.all isDigit s
        readInteger = T.foldl' (\n c -> n * 10 + toInteger (fromEnum c - fromEnum '0')) 0
