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
import Owl.Interface.Controller.Form (FieldError (..), FieldProblem (..))
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))
import Owl.Interface.Session (Failure (..))


presentFieldErrors :: [FieldError] -> Notice
presentFieldErrors = Notice Failed . map line
    where
        line (FieldError key problem) =
            key <> ": " <> case problem of
                Missing -> "required"
                NotADate -> "not a date (YYYY-MM-DD)"
                NotAnAmount -> "not an amount (digits, with or without commas)"
                NotOneOf names -> "choose one of " <> T.intercalate ", " names


presentFailure :: Failure -> Notice
presentFailure =
    Notice Failed . \case
        Refused e -> refused e
        NotSaved e -> notSaved e
        Diverged ->
            [ "The book has diverged into branches, so nothing was recorded."
            , "Merge the branches before recording again."
            ]
    where
        refused = \case
            InvalidRequest es ->
                "The request could not be read; nothing was recorded:" : map (("  " <>) . T.pack . show) es
            Rejected es ->
                ("The book refused the change; nothing was recorded:" : map (("  " <>) . errorName) es)
                    <> ["Correct the input and try again."]
            TransactionRejected e -> ["The transaction could not be applied: " <> errorName e]
            NothingToRecord -> ["There is nothing to record."]
        notSaved = \case
            Locked _ -> ["Another process is writing the book; nothing was recorded. Try again."]
            Stale _ _ ->
                [ "The book changed on disk since it was opened; nothing was recorded."
                , "Quit and reopen owl to see the latest book."
                ]
            AlreadyStored _ -> ["A transaction with the same id is already stored; nothing was overwritten. Try again."]
            Corrupt path _ -> ["A transaction file cannot be read: " <> T.pack path, "Restore it from a backup."]
            StoreLineage es -> ["The stored transactions do not form one history: " <> T.intercalate ", " (map errorName es)]
            StoreReplay e -> ["The stored transactions cannot be replayed: " <> errorName e]
            StoreFailed message ->
                [ "The book could not be written: " <> T.pack message
                , "Check the folder's permissions and free space."
                ]


{- | 規則の名前（構成子）だけを示す。包む構成子（@…Error@）は中身の名前まで辿る。
値（識別子・金額・摘要）は出さない（NFR-SEC-007）。詳しい値は、識別子で記録を照会して確かめる。
-}
errorName :: Data a => a -> Text
errorName = T.intercalate " / " . path
    where
        path :: Data d => d -> [Text]
        path x =
            let
                name = showConstr (toConstr x)
            in
                T.pack name : case gmapQ path x of
                    [inner] | "Error" `isSuffixOf` name -> inner
                    _ -> []
