{- | 複数のユースケースが共有する入力の詰め替え：経済的事実の内容・仕訳明細・会計判断・消込の内容・証憑のファイル・耐用年数の見積り・締めの承認（Port）。

利用者が入力する形（科目コード・短縮 ID・整数の金額）を、ドメインの入力に詰め替える。
問題は集めて返し、ドメインの検証（判断の可否・仕訳の貸借など）は行わない。
-}
module Owl.Application.Port.Resolve.Input
    ( FactContentRequest (..)
    , resolveFactContent
    , LineRequest (..)
    , resolveLineInput
    , OutcomeRequest (..)
    , DecisionRequest (..)
    , resolveDecisionInput
    , JournalRequest (..)
    , toJournalTarget
    , AllocationRequest (..)
    , ClearingRequest (..)
    , resolveClearingInput
    , EvidenceFileRequest (..)
    , resolveEvidenceInput
    , EstimateRequest (..)
    , toEstimateInput
    , AckRequest (..)
    , resolveAck
    )
where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Owl.Application.Port.Resolve.Error
import Owl.Application.Port.Resolve.Reference (resolveLine, resolveResource, resolveSubject)
import Owl.Application.Port.Resolve.Value
    ( resolveAccount
    , resolveAmount
    , resolveContentHash
    , resolveReason
    )
import Owl.Domain.Asset (EstimateInput (..))
import Owl.Domain.Book (BookState, bookAssets, bookChart, bookLedger)
import Owl.Domain.Book.Account (Side)
import Owl.Domain.Clearing (AllocationInput (..), ClearingInput (..))
import Owl.Domain.Closing (Ack (..))
import Owl.Domain.Decision (DecisionInput (..), DecisionKind, JournalTarget (..), Outcome (..))
import Owl.Domain.Evidence (EvidenceInput (..), EvidenceKind)
import Owl.Domain.Fact (FactContent (..), FactDates, FactKind)
import Owl.Domain.Ledger.Journal (EntryId, EntryKind (..), LineInput (..))
import Owl.Domain.Policy (Treatment)
import Owl.Domain.Shared.Actor (Actor)
import Owl.Domain.Shared.Money (Currency (..), Money (..), toMoney)


-- | 経済的事実の内容。金額は機能通貨の正の整数で、取引の向きは種類で表す。
data FactContentRequest = FactContentRequest
    { fcKind :: FactKind
    , fcDates :: FactDates
    , fcDescription :: Text
    , fcCounterparty :: Maybe Text
    , fcAmount :: Integer
    , fcItems :: [Text]
    , fcContract :: Maybe Text
    }
    deriving stock (Eq, Show)


resolveFactContent :: FactContentRequest -> Resolving FactContent
resolveFactContent request =
    ( \money ->
        FactContent
            { kind = fcKind request
            , dates = fcDates request
            , description = fcDescription request
            , counterparty = fcCounterparty request
            , amount = toMoney money
            , items = fcItems request
            , contract = fcContract request
            }
    )
        <$> resolved (resolveAmount (fcAmount request))


-- | 仕訳明細。科目はコードで、資源（固定資産）は短縮 ID（@AST-@）で指定する。
data LineRequest = LineRequest
    { lrAccount :: Text
    , lrSide :: Side
    , lrAmount :: Integer
    , lrCounterparty :: Maybe Text
    , lrDueDate :: Maybe Day
    , lrMemo :: Maybe Text
    , lrResource :: Maybe Text
    -- ^ 資産計上・償却・処分の明細が対象とする資源
    }
    deriving stock (Eq, Show)


resolveLineInput :: BookState -> LineRequest -> Resolving LineInput
resolveLineInput state request =
    ( \account money resource ->
        LineInput
            { liAccount = account
            , liSide = lrSide request
            , liAmount = money
            , liCounterparty = lrCounterparty request
            , liDueDate = lrDueDate request
            , liMemo = lrMemo request
            , liResource = resource
            }
    )
        <$> resolved (resolveAccount (bookChart state) (lrAccount request))
        <*> resolved (resolveAmount (lrAmount request))
        <*> traverse (resolved . resolveResource (bookAssets state)) (lrResource request)


data OutcomeRequest = PostLines (NonEmpty LineRequest) | NoPostingBecause (Maybe Text)
    deriving stock (Eq, Show)


{- | 会計判断の内容。対象は短縮 ID（@EVT-@・@DEC-@・@JE-@）で指定する。
理由を省略したときに既定の理由を使えるかは、ドメインが方針から判断する。
-}
data DecisionRequest = DecisionRequest
    { drSubjects :: NonEmpty Text
    , drKind :: DecisionKind
    , drTreatment :: Treatment
    , drOutcome :: OutcomeRequest
    , drReason :: Maybe Text
    , drBasisFacts :: [(Text, Text)]
    , drEffectiveOn :: Day
    , drManual :: Bool
    }
    deriving stock (Eq, Show)


-- | 判断者と判断日は、リクエストではなく実行の文脈から与える。
resolveDecisionInput :: BookState -> Actor -> Day -> DecisionRequest -> Resolving DecisionInput
resolveDecisionInput state actor decidedOn request =
    ( \subjects outcome reason ->
        DecisionInput
            { inputSubjects = subjects
            , inputKind = drKind request
            , inputTreatment = drTreatment request
            , inputOutcome = outcome
            , inputReason = reason
            , inputBasisFacts = drBasisFacts request
            , inputEstimates = []
            , inputCalculation = Nothing
            , inputActor = actor
            , inputDecidedOn = decidedOn
            , inputEffectiveOn = drEffectiveOn request
            , inputManual = drManual request
            }
    )
        <$> traverse (resolved . resolveSubject state) (drSubjects request)
        <*> outcomeOf (drOutcome request)
        <*> traverse (resolved . resolveReason "reason") (drReason request)
    where
        outcomeOf = \case
            PostLines ls -> Postings <$> traverse (resolveLineInput state) ls
            NoPostingBecause note -> pure (NoPosting note)


-- | 判断の確定時に作る仕訳。通常の仕訳として作り、@jrPost@ なら同じ Tx で確定する。
data JournalRequest = JournalRequest
    { jrDescription :: Text
    , jrPost :: Bool
    }
    deriving stock (Eq, Show)


toJournalTarget :: EntryId -> JournalRequest -> JournalTarget
toJournalTarget entry request =
    JournalTarget
        { targetEntry = entry
        , targetKind = Regular
        , targetDescription = jrDescription request
        , targetPost = jrPost request
        , targetPostingKey = Nothing
        }


-- | 消込の配分。発生側と決済側の仕訳明細を @JE-xxxxxxxx/n@ の形で指定する。
data AllocationRequest = AllocationRequest
    { arOrigination :: Text
    , arResolution :: Text
    , arAmount :: Integer
    }
    deriving stock (Eq, Show)


-- | 消込の内容（記録と訂正で共有する）。科目はコードで指定する。
data ClearingRequest = ClearingRequest
    { crAccount :: Text
    , crDate :: Day
    , crAllocations :: [AllocationRequest]
    , crMemo :: Maybe Text
    }
    deriving stock (Eq, Show)


resolveClearingInput :: BookState -> ClearingRequest -> Resolving ClearingInput
resolveClearingInput state request =
    ( \account allocations ->
        ClearingInput
            { ciAccount = account
            , ciAppliedOn = crDate request
            , ciAllocations = allocations
            , ciMemo = crMemo request
            }
    )
        <$> resolved (resolveAccount (bookChart state) (crAccount request))
        <*> traverse allocation (crAllocations request)
    where
        allocation a =
            AllocationInput
                <$> resolved (resolveLine (bookLedger state) (arOrigination a))
                <*> resolved (resolveLine (bookLedger state) (arResolution a))
                <*> resolved (resolveAmount (arAmount a))


-- | 証憑のファイル。内容ハッシュ・大きさ・種類は Infrastructure がファイルから求めて渡す。
data EvidenceFileRequest = EvidenceFileRequest
    { efHash :: Text
    , efSize :: Integer
    , efMediaType :: Text
    , efOriginalName :: Text
    , efKind :: EvidenceKind
    , efIssuedOn :: Maybe Day
    , efIssuer :: Maybe Text
    , efNote :: Maybe Text
    }
    deriving stock (Eq, Show)


resolveEvidenceInput :: EvidenceFileRequest -> Resolving EvidenceInput
resolveEvidenceInput request =
    ( \hash ->
        EvidenceInput
            { eiHash = hash
            , eiSize = efSize request
            , eiMediaType = efMediaType request
            , eiOriginalName = efOriginalName request
            , eiKind = efKind request
            , eiIssuedOn = efIssuedOn request
            , eiIssuer = efIssuer request
            , eiNote = efNote request
            }
    )
        <$> resolved (resolveContentHash (efHash request))


-- | 定額法の見積り：耐用年数（月数）と残存価額。妥当性はドメインが判断する。
data EstimateRequest = EstimateRequest
    { erUsefulLifeMonths :: Int
    , erResidual :: Integer
    }
    deriving stock (Eq, Show)


toEstimateInput :: EstimateRequest -> EstimateInput
toEstimateInput request = EstimateInput (erUsefulLifeMonths request) (Money JPY (erResidual request))


-- | 締めで承認する検証（警告・未実施）。承認には理由を必須とする。
data AckRequest = AckRequest
    { akCheck :: Text
    , akReason :: Text
    }
    deriving stock (Eq, Show)


resolveAck :: AckRequest -> Resolving Ack
resolveAck request = Ack (akCheck request) <$> resolved (resolveReason "reason" (akReason request))
