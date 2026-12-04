{- | プレゼンター：入力欄・ユースケース・保存の失敗。何が起きたか・帳簿が変わっていないこと・どう直すかを示す。

失敗には識別子と原因の名前だけを出し、摘要・取引先・金額は出さない（NFR-SEC-007）。
-}
module Owl.Interface.Presenter.Failure
    ( presentFieldErrors
    , presentFailure
    )
where

import Data.Data (Data, gmapQ, showConstr, toConstr)
import Data.List (isSuffixOf)
import Data.Text (Text)

import Data.Text qualified as T

import Owl.Application.Command.Error (AppError (..))
import Owl.Infrastructure.TxStore (StoreError (..))
import Owl.Interface.Catalog.Failure
import Owl.Interface.Catalog.Form (fieldErrorText)
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Controller.Form (FieldError (..))
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))
import Owl.Interface.Session (Failure (..))


-- | 読めない欄ごとに、欄の名前（@label@ が画面の言語で引く）と受け付ける入力を示す。
presentFieldErrors :: Language -> (f -> Text) -> [FieldError f] -> Notice
presentFieldErrors lang label = Notice Failed . map (\(FieldError key problem) -> fieldErrorText lang (label key) problem)


presentFailure :: Language -> Failure -> Notice
presentFailure lang =
    Notice Failed . \case
        Refused e -> refused e
        NotSaved e -> notSaved e
        Diverged -> [say DivergedMessage, say MergeFirst]
    where
        say = failureText lang
        refused = \case
            InvalidRequest es -> say RequestUnreadable : map ((detailIndent <>) . T.pack . show) es
            Rejected es -> (say BookRefused : map ((detailIndent <>) . errorName) es) <> [say CorrectAndRetry]
            TransactionRejected e -> [say (TransactionNotApplied (errorName e))]
            NothingToRecord -> [say NothingToRecordMessage]
        notSaved = \case
            Locked _ -> [say LockedMessage]
            Stale _ _ -> [say StaleMessage, say ReopenToSeeLatest]
            AlreadyStored _ -> [say AlreadyStoredMessage]
            Corrupt path _ -> [say (CorruptFile (T.pack path)), say RestoreFromBackup]
            StoreLineage es -> [say (NotOneHistory (T.intercalate listSeparator (map errorName es)))]
            StoreReplay e -> [say (CannotReplay (errorName e))]
            StoreFailed message -> [say (WriteFailed (T.pack message)), say CheckFolder]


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
