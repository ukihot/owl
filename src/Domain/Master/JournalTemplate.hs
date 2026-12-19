{- | 仕訳辞書（Master、設計書 6.23.4、FR-MST-005）。

よく使う仕訳の型。入力補助に限る：展開（'expandTemplate'）は編集可能な下書きの入力を
作るだけで、仕訳を確定しない（MS8）。展開後の仕訳は辞書 ID に依存せず、辞書の変更・
使用停止で過去の仕訳や作成済み下書きは変わらない。

'JournalTemplate' と 'JournalTemplateState' の構成子は公開しない。状態を変えられるのは
'decide' が検証して返した 'JournalTemplateEvent' を 'applyEvent' することだけである。
使用停止は削除ではなく、過去の記録からの参照は解決できる（MS4）。

明細の参照（科目・補助科目・取引先）は、登録・変更・再開・展開の時点で
'JournalTemplateContext' に対して検証する。使えなくなった参照を持つ辞書は、
内容を直すまで再開も展開もできない。
-}
module Domain.Master.JournalTemplate
    ( JournalTemplateId
    , TemplateLine (..)
    , JournalTemplateInput (..)
    , JournalTemplateStatus (..)
    , JournalTemplate
    , journalTemplateId
    , journalTemplateContent
    , journalTemplateStatus
    , isActive
    , JournalTemplateState
    , emptyJournalTemplates
    , findJournalTemplate
    , findAllJournalTemplates
    , JournalTemplateProblem (..)
    , findJournalTemplateProblem
    , JournalTemplateContext (..)
    , JournalTemplateCommand (..)
    , JournalTemplateEvent (..)
    , JournalTemplateError (..)
    , decide
    , applyEvent
    , expandTemplate
    )
where

import Data.Data (Data)
import Data.Foldable (toList, traverse_)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Book.Account
    ( AccountId
    , ChartState
    , Side (..)
    , SubaccountId
    , SubaccountRequirement (..)
    )
import Domain.Ledger.JournalEntry (DraftInput (..), EntryKind (..), LineInput (..), Origin (..))
import Domain.Management.Tags (emptyLineTags)
import Domain.Master.Counterparty (CounterpartyId, CounterpartyProblem, CounterpartyState)
import Domain.Shared.Id
import Domain.Shared.Money (Currency (..), Money (..), Positive, minor, toMoney)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation (Validation, check, failure, toEither)

import Domain.Book.Account qualified as Account
import Domain.Master.Counterparty qualified as Counterparty


type JournalTemplateId = Id 'KJournalTemplate


-- | 辞書の明細の型。金額は空欄にでき、記帳のときに入力する（FR-MST-005）。
data TemplateLine = TemplateLine {
    tlAccount :: AccountId
    , tlSubaccount :: Maybe SubaccountId
    , tlCounterparty :: Maybe CounterpartyId
    , tlSide :: Side
    , tlAmount :: Maybe Positive
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 利用者が入力する仕訳辞書の内容。
data JournalTemplateInput = JournalTemplateInput {
    jtName :: Text
    , jtSearchTerms :: [Text]
    , jtDescription :: Text
    , jtLines :: NonEmpty TemplateLine
    }
    deriving stock (Data, Eq, Generic, Show)


data JournalTemplateStatus = Active | Inactive Reason
    deriving stock (Data, Eq, Generic, Show)


data JournalTemplate = JournalTemplate {
    journalTemplateId :: JournalTemplateId
    , journalTemplateContent :: JournalTemplateInput
    , journalTemplateStatus :: JournalTemplateStatus
    }
    deriving stock (Data, Eq, Generic, Show)


newtype JournalTemplateState = JournalTemplateState (Map JournalTemplateId JournalTemplate)
    deriving stock (Data, Eq, Generic, Show)


-- | 展開に使えない理由（MS4）。
data JournalTemplateProblem = UnknownJournalTemplate | InactiveJournalTemplate
    deriving stock (Data, Eq, Generic, Show)


-- | 明細の参照を検証するための、科目表と取引先の状態。
data JournalTemplateContext = JournalTemplateContext {
    templateChart :: ChartState
    , templateCounterparties :: CounterpartyState
    }
    deriving stock (Eq, Show)


data JournalTemplateCommand
    = RegisterJournalTemplate JournalTemplateId JournalTemplateInput
    | ChangeJournalTemplate JournalTemplateId JournalTemplateInput Reason
    | DeactivateJournalTemplate JournalTemplateId Reason
    | ReactivateJournalTemplate JournalTemplateId Reason
    deriving stock (Data, Eq, Generic, Show)


data JournalTemplateEvent
    = JournalTemplateRegistered JournalTemplateId JournalTemplateInput
    | JournalTemplateChanged JournalTemplateId JournalTemplateInput Reason
    | JournalTemplateDeactivated JournalTemplateId Reason
    | JournalTemplateReactivated JournalTemplateId Reason
    deriving stock (Data, Eq, Generic, Show)


data JournalTemplateError
    = DuplicateJournalTemplateId JournalTemplateId
    | JournalTemplateNotFound JournalTemplateId
    | BlankJournalTemplateName
    | BlankJournalTemplateDescription
    | BlankSearchTerm
    | -- | 重複した検索語（前後の空白を除き、小文字化した形）
      DuplicateSearchTerm Text
    | NoDebitTemplateLine
    | NoCreditTemplateLine
    | -- | 全明細の金額が固定で、借方合計と貸方合計が合わない
      UnbalancedTemplate Money Money
    | JournalTemplateUnchanged JournalTemplateId
    | JournalTemplateAlreadyInactive JournalTemplateId
    | JournalTemplateAlreadyActive JournalTemplateId
    | -- | 明細番号（1 から）と、使えない参照
      UnknownAccountOnTemplateLine Int AccountId
    | AggregateAccountOnTemplateLine Int AccountId
    | InactiveAccountOnTemplateLine Int AccountId
    | SubaccountMismatchOnTemplateLine Int SubaccountId AccountId
    | InactiveSubaccountOnTemplateLine Int SubaccountId
    | RequiredSubaccountMissingOnTemplateLine Int AccountId
    | CounterpartyUnavailableOnTemplateLine Int CounterpartyId CounterpartyProblem
    | -- | 展開（MS8）
      JournalTemplateInactive JournalTemplateId
    | MissingAmountOnTemplateLine Int
    | UnknownAmountLine Int
    | DuplicateAmountLine Int
    deriving stock (Data, Eq, Generic, Show)


isActive :: JournalTemplate -> Bool
isActive = (== Active) . journalTemplateStatus


emptyJournalTemplates :: JournalTemplateState
emptyJournalTemplates = JournalTemplateState Map.empty


findJournalTemplate :: JournalTemplateId -> JournalTemplateState -> Maybe JournalTemplate
findJournalTemplate i (JournalTemplateState m) = Map.lookup i m


findAllJournalTemplates :: JournalTemplateState -> [JournalTemplate]
findAllJournalTemplates (JournalTemplateState m) = Map.elems m


-- | 展開に使えるか（MS4）。使用停止した辞書自体は引ける。
findJournalTemplateProblem
    :: JournalTemplateState -> JournalTemplateId -> Maybe JournalTemplateProblem
findJournalTemplateProblem state i = case findJournalTemplate i state of
    Nothing -> Just UnknownJournalTemplate
    Just template
        | isActive template -> Nothing
        | otherwise -> Just InactiveJournalTemplate


blank :: Text -> Bool
blank = T.null . T.strip


-- | 入力の自己検証：名称・摘要は空でなく、検索語は空でなく重複せず、借方と貸方の両方がある。
validateInput :: JournalTemplateInput -> Validation [JournalTemplateError] ()
validateInput input =
    check (not (blank (jtName input))) BlankJournalTemplateName
        *> check (not (blank (jtDescription input))) BlankJournalTemplateDescription
        *> check (not (any blank (jtSearchTerms input))) BlankSearchTerm
        *> traverse_ (failure . pure . DuplicateSearchTerm) duplicateTerms
        *> check (any ((== Debit) . tlSide) lines') NoDebitTemplateLine
        *> check (any ((== Credit) . tlSide) lines') NoCreditTemplateLine
        *> check balanced (UnbalancedTemplate (yen debit) (yen credit))
    where
        lines' = toList (jtLines input)
        yen = Money JPY
        -- 全明細の金額が固定のときだけ、型の時点で貸借を判定する。
        -- 空欄のある型は、記帳のときに金額を入れてから転記で判定する。
        amounts = [(tlSide line, minor (toMoney amount)) | line <- lines', Just amount <- [tlAmount line]]
        debit = sum [n | (Debit, n) <- amounts]
        credit = sum [n | (Credit, n) <- amounts]
        balanced = length amounts /= length lines' || debit == credit
        normalized = [T.toCaseFold (T.strip term) | term <- jtSearchTerms input, not (blank term)]
        duplicateTerms =
            Map.keys (Map.filter (> (1 :: Int)) (Map.fromListWith (+) [(term, 1) | term <- normalized]))


-- | 明細の参照が今使えるか（MS4）。明細ごとに誤りを集める。
validateReferences
    :: JournalTemplateContext -> JournalTemplateInput -> Validation [JournalTemplateError] ()
validateReferences context input =
    traverse_ validateLine (zip [1 ..] (toList (jtLines input)))
    where
        chart = templateChart context
        validateLine (n, line) = accountProblems *> subaccountProblems *> counterpartyProblems
            where
                account = Account.findAccount (tlAccount line) chart
                accountProblems = case account of
                    Nothing -> failure [UnknownAccountOnTemplateLine n (tlAccount line)]
                    Just found
                        | Account.status found /= Account.Active ->
                            failure [InactiveAccountOnTemplateLine n (tlAccount line)]
                        | not (Account.postable found) ->
                            failure [AggregateAccountOnTemplateLine n (tlAccount line)]
                        | otherwise -> pure ()
                subaccountProblems = case tlSubaccount line of
                    Just sub -> case Account.findSubaccount (tlAccount line) sub chart of
                        Nothing -> failure [SubaccountMismatchOnTemplateLine n sub (tlAccount line)]
                        Just found
                            | Account.subaccountStatus found /= Account.Active ->
                                failure [InactiveSubaccountOnTemplateLine n sub]
                            | otherwise -> pure ()
                    Nothing -> case account of
                        Just found
                            | Account.subaccountRequirement found == Required ->
                                failure [RequiredSubaccountMissingOnTemplateLine n (tlAccount line)]
                        _ -> pure ()
                counterpartyProblems = case tlCounterparty line of
                    Nothing -> pure ()
                    Just party ->
                        traverse_
                            (failure . pure . CounterpartyUnavailableOnTemplateLine n party)
                            (Counterparty.findCounterpartyProblem party (templateCounterparties context))


validateContent
    :: JournalTemplateContext -> JournalTemplateInput -> Validation [JournalTemplateError] ()
validateContent context input = validateInput input *> validateReferences context input


-- | コマンドを検証してイベントを返す。
decide
    :: JournalTemplateContext
    -> JournalTemplateCommand
    -> JournalTemplateState
    -> Either [JournalTemplateError] [JournalTemplateEvent]
decide context command state = case command of
    RegisterJournalTemplate i content ->
        toEither $
            [JournalTemplateRegistered i content]
                <$ ( check (isNothing (findJournalTemplate i state)) (DuplicateJournalTemplateId i)
                        *> validateContent context content
                   )
    ChangeJournalTemplate i content r -> withTemplate i \template ->
        toEither $
            [JournalTemplateChanged i content r]
                <$ ( validateContent context content
                        *> check (journalTemplateContent template /= content) (JournalTemplateUnchanged i)
                   )
    DeactivateJournalTemplate i r -> withTemplate i \template ->
        if isActive template
            then Right [JournalTemplateDeactivated i r]
            else Left [JournalTemplateAlreadyInactive i]
    ReactivateJournalTemplate i r -> withTemplate i \template ->
        if isActive template
            then Left [JournalTemplateAlreadyActive i]
            else
                toEither $
                    [JournalTemplateReactivated i r]
                        <$ validateReferences context (journalTemplateContent template)
    where
        withTemplate i k = maybe (Left [JournalTemplateNotFound i]) k (findJournalTemplate i state)


-- | 検証済みのイベントを反映する。検証はしない（設計書 4.3 規則1）。
applyEvent :: JournalTemplateState -> JournalTemplateEvent -> JournalTemplateState
applyEvent (JournalTemplateState m) = \case
    JournalTemplateRegistered i content ->
        JournalTemplateState (Map.insert i (JournalTemplate i content Active) m)
    JournalTemplateChanged i content _ -> on i \template -> template {journalTemplateContent = content}
    JournalTemplateDeactivated i r -> on i \template -> template {journalTemplateStatus = Inactive r}
    JournalTemplateReactivated i _ -> on i \template -> template {journalTemplateStatus = Active}
    where
        on i f = JournalTemplateState (Map.adjust f i m)


{- | 辞書を編集可能な下書きの入力へ展開する（MS8）。

金額は明細番号で上書き・補完する。固定した金額は既定値で、上書きできる。
空欄のままの明細があれば拒否する（下書きの明細には金額が要る）。
摘要は上書きでき、省略すれば辞書の摘要を使う。
ここでは仕訳を作らず、確定もしない。呼び出し側が下書きとして記録し、
転記は利用者の明示的な操作で行う。由来は手入力として残し、辞書 ID には依存しない。
-}
expandTemplate
    :: JournalTemplateContext
    -> Day
    -> Maybe Text
    -> [(Int, Positive)]
    -> Reason
    -> JournalTemplate
    -> Either [JournalTemplateError] DraftInput
expandTemplate context date description amounts reason template =
    toEither $
        DraftInput Regular date chosenDescription lines' (Manual reason) Nothing Nothing
            <$ ( check (isActive template) (JournalTemplateInactive (journalTemplateId template))
                    *> check (not (any blank description)) BlankJournalTemplateDescription
                    *> validateReferences context content
                    *> amountProblems
               )
    where
        content = journalTemplateContent template
        chosenDescription = maybe (jtDescription content) id description
        numbered = zip [1 ..] (toList (jtLines content))
        given = Map.fromList amounts
        amountOf n line = maybe (tlAmount line) Just (Map.lookup n given)
        lines' =
            [ LineInput
                (tlAccount line)
                (tlSubaccount line)
                (tlSide line)
                amount
                (tlCounterparty line)
                Nothing
                Nothing
                Nothing
                emptyLineTags
            | (n, line) <- numbered
            , Just amount <- [amountOf n line]
            ]
        amountProblems =
            traverse_
                (failure . pure . MissingAmountOnTemplateLine)
                [n | (n, line) <- numbered, isNothing (amountOf n line)]
                *> traverse_
                    (failure . pure . UnknownAmountLine)
                    [n | (n, _) <- amounts, n `notElem` map fst numbered]
                *> traverse_ (failure . pure . DuplicateAmountLine) duplicates
        duplicates =
            Map.keys
                ( Map.filter
                    (> (1 :: Int))
                    (Map.fromListWith (+) [(n, 1) | (n, _) <- amounts])
                )
