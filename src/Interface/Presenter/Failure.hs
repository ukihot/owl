{- | プレゼンター：入力欄・ユースケース・保存の失敗。帳簿が変わっていないことと、
失敗ごとにコード・何が起きたか・なぜ・どう直すかを示す（11.5, UX-012）。

科目はコードと名前、記録は短縮 ID で示し、摘要・取引先名・証憑の内容は出さない（NFR-SEC-007）。
説明の文言がまだない規則は、規則の名前（構成子）を示す。同じ説明は一度だけ示す。
-}
module Interface.Presenter.Failure
    ( presentFieldErrors
    , presentFailure
    , FailureLabels
    , labelsFor
    , plainLabels
    , errorName
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.Data (Data, gmapQ, showConstr, toConstr)
import Data.List (isSuffixOf)
import Data.Text (Text)

import Data.Text qualified as T

import Application.Command.Error (AppError (..))
import Application.Port.Resolve.Reference (displayEntryIn)
import Domain.Book (BookError (..), BookState, bookChart, bookLedger)
import Domain.Shared.Id (displayId)
import Infrastructure.OpenBook (Failure (..), StoreError (..), StoreReason (..))
import Interface.Catalog.Failure
import Interface.Catalog.Failure.Journal (journalExplanation)
import Interface.Catalog.Failure.Reason (storeReasonText)
import Interface.Catalog.Failure.Request (requestExplanation)
import Interface.Catalog.Form (fieldErrorText)
import Interface.Catalog.Language (Language)
import Interface.Controller.Form (FieldError (..))
import Interface.Presenter.Notice (Notice (..), Tone (..))

import Domain.Book.Account qualified as Account
import Domain.Decision qualified as Decision


-- | 読めない欄ごとに、欄の名前（@label@ が画面の言語で引く）と受け付ける入力を示す。
presentFieldErrors :: Language -> (f -> Text) -> [FieldError f] -> Notice
presentFieldErrors lang label = Notice Failed . map (\(FieldError key problem) -> fieldErrorText lang (label key) problem)


-- | 帳簿の科目表と仕訳から、説明に使う表示を作る。
labelsFor :: BookState -> FailureLabels
labelsFor state =
    FailureLabels {
        accountLabel = \a -> maybe (displayId a) named (Account.findAccount a chart)
        , subaccountLabel = \s ->
            case [ sub
                 | account <- Account.findAllAccounts chart
                 , Just sub <- [Account.findSubaccount (Account.accountId account) s chart]
                 ] of
                sub : _ -> namedAccount (Account.subaccountCode sub) (Account.subaccountName sub)
                [] -> displayId s
        , entryLabel = displayEntryIn (bookLedger state)
        }
    where
        chart = bookChart state
        named account = namedAccount (Account.code account) (Account.name account)


-- | 帳簿を開けていないときの表示（短縮 ID だけ）。
plainLabels :: FailureLabels
plainLabels = FailureLabels displayId displayId displayId


presentFailure :: Language -> FailureLabels -> Failure -> Notice
presentFailure lang labels =
    Notice Failed . \case
        Refused e -> refused e
        NotSaved e -> notSaved e
        Diverged -> [say DivergedMessage, say MergeFirst]
    where
        say = failureText lang
        refused = \case
            InvalidRequest es -> say RequestUnreadable : explained (map (Right . requestExplanation lang) es)
            Rejected es -> (say BookRefused : explained (map bookExplanation es)) <> [say CorrectAndRetry]
            TransactionRejected e -> [say (TransactionNotApplied (errorName e))]
            NothingToRecord -> [say NothingToRecordMessage]
        explained = concatMap (either (pure . (detailIndent <>)) (explanationLines lang)) . nubOrd
        -- 説明の文言がある規則は説明を、ない規則は名前を返す
        bookExplanation = \case
            BookJournalError e -> Right (journal e)
            BookDecisionError (Decision.DecisionPostingError e) -> Right (journal e)
            other -> Left (errorName other)
        journal = journalExplanation lang labels
        notSaved = \case
            Locked _ _ -> [say LockedMessage, say UnlockHint]
            Stale _ _ -> [say StaleMessage, say ReopenToSeeLatest]
            AlreadyStored _ -> [say AlreadyStoredMessage]
            Unreadable path _ -> [say (CorruptFile (T.pack path)), say RestoreFromBackup]
            UnsupportedFormat path n -> [say (NewerFormat (T.pack path) n)]
            MissingIdentity path -> [say (IdentityMissing (T.pack path)), say RestoreFromBackup]
            BookExists path -> [say (BookAlreadyThere (T.pack path)), say ChooseAnotherFolder]
            Equivocation tx -> [say (TwoContents (displayId tx)), say RestoreFromBackup]
            Unhealthy problems ->
                [ say (IntegrityFailed (T.intercalate listSeparator (map errorName problems)))
                , say RestoreFromBackup
                ]
            StoreLineage es -> [say (NotOneHistory (T.intercalate listSeparator (map errorName es)))]
            StoreReplay e -> [say (CannotReplay (errorName e))]
            StoreFailed KeyStoreUnavailableReason ->
                [say KeyStoreUnavailableMessage, say KeyStoreHint]
            StoreFailed reason -> [say (WriteFailed (storeReasonText lang reason)), say CheckFolder]


{- | 規則の名前（構成子）だけを示す。包む構成子（@…Error@）は中身の名前まで辿る。
値（識別子・金額・摘要）は出さない（NFR-SEC-007）。詳しい値は、識別子で記録を照会して確かめる。
-}
errorName :: Data a => a -> Text
errorName = T.intercalate nameSeparator . path
    where
        path :: Data d => d -> [Text]
        path x =
            let
                name = showConstr (toConstr x)
            in
                T.pack name : case gmapQ path x of
                    [inner] | wrapperSuffix `isSuffixOf` name -> inner
                    _ -> []
