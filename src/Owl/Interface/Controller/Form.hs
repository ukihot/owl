{- | コントローラーの共通部分：入力欄（文字列）の読み取り。

ここで止めるのは、日付・金額・選択肢として読めない入力だけで、
値の妥当性（理由が空・金額が零 等）はユースケースとドメインが判断する。
-}
module Owl.Interface.Controller.Form
    ( Form
    , UseCase
    , FieldError (..)
    , FieldProblem (..)
    , Fields
    , text
    , optional
    , required
    , choice
    , date
    , amount
    , yesNo
    , showDay
    )
where

import Data.Char (isDigit)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Text.Read (readMaybe)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Owl.Application.Command.Env (CommandEnv, Committed)
import Owl.Application.Command.Error (AppError)
import Owl.Domain.Book (BookState)
import Owl.Domain.Shared.Validation (Validation, failure, ok)


-- | 入力欄の名前と値。
type Form = Map Text Text


type UseCase r = CommandEnv -> BookState -> Either AppError (Committed r)


data FieldError = FieldError Text FieldProblem
    deriving stock (Eq, Show)


data FieldProblem
    = Missing
    | NotADate
    | NotAnAmount
    | NotOneOf [Text]
    deriving stock (Eq, Show)


-- | 読めない欄をすべて集める。
type Fields = Validation [FieldError]


-- | 欄の値（前後の空白は除く）。欄がなければ 'Missing'。値の妥当性はドメインが判断する。
text :: Form -> Text -> Fields Text
text form key = maybe (failure [FieldError key Missing]) (ok . T.strip) (Map.lookup key form)


-- | 空なら省く欄。
optional :: Form -> Text -> Fields (Maybe Text)
optional form key = (\v -> if T.null v then Nothing else Just v) <$> text form key


-- | 読み取れなければ止める欄。空なら 'Missing'。
required :: Form -> Text -> (Text -> Maybe a) -> FieldProblem -> Fields a
required form key parse problem = case T.strip <$> Map.lookup key form of
    Nothing -> failure [FieldError key Missing]
    Just "" -> failure [FieldError key Missing]
    Just v -> maybe (failure [FieldError key problem]) ok (parse v)


choice :: Form -> Text -> [(Text, a)] -> Fields a
choice form key table = required form key (`lookup` table) (NotOneOf (map fst table))


-- | 存在しない日（2 月 30 日など）は読み取れない。
date :: Form -> Text -> Fields Day
date form key = required form key (iso8601ParseM . T.unpack) NotADate


-- | 桁区切りのカンマを許す、符号のない整数（最小通貨単位）。
amount :: Form -> Text -> Fields Integer
amount form key = required form key readAmount NotAnAmount
    where
        readAmount t
            | not (T.null digits) && T.all isDigit digits = readMaybe (T.unpack digits)
            | otherwise = Nothing
            where
                digits = T.filter (/= ',') t


-- | 「はい」と読めない答えを同意として扱わない（J10 の明示的な要求など）。
yesNo :: [(Text, Bool)]
yesNo = [("yes", True), ("no", False)]


showDay :: Day -> Text
showDay = T.pack . show
