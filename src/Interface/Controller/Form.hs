{- | コントローラーの共通部分：入力欄（文字列）の読み取り。

入力欄は機能ごとの型 @f@ で名前を付ける（画面の言語を変えても入力欄の同一性は変わらない）。
ここで止めるのは、日付・金額・選択肢として読めない入力だけで、
値の妥当性（理由が空・金額が零 等）はユースケースとドメインが判断する。
-}
module Interface.Controller.Form
    ( Form
    , FormKey (..)
    , UseCase
    , FieldError (..)
    , FieldProblem (..)
    , Fields
    , text
    , optional
    , required
    , parsed
    , choice
    , choices
    , date
    , amount
    , yesNo
    , showDay
    )
where

import Data.Char (isDigit)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Text.Read (readMaybe)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Application.Command.Env (CommandEnv, Committed)
import Application.Command.Error (AppError)
import Domain.Book (BookState)
import Domain.Shared.Validation (Validation, failure, ok, toEither)
import Interface.Catalog.Token (digitSeparator, listSeparator, yesNoTokens)


{- | 入力欄の画面の操作（既定のキーと説明は 'Interface.Catalog.Keys'）。どれにも当たらないキーは入力欄が受ける。
文字のキー（@m@ など）は入力に使うので、ここには割り当てない。
-}
data FormKey
    = NextField
    | PreviousField
    | SubmitForm
    | CancelForm
    | -- | 候補を選ぶ・マスタを開く（科目・取引先・拠点の欄だけ、FR-MST-007）
      ChooseSuggestion
    | BrowseMaster
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄とその値。
type Form f = Map f Text


type UseCase r = CommandEnv -> BookState -> Either AppError (Committed r)


data FieldError f = FieldError f FieldProblem
    deriving stock (Eq, Show)


data FieldProblem
    = Missing
    | NotADate
    | NotAnAmount
    | NotOneOf [Text]
    | NotTemplateLines
    | NotTemplateAmounts
    deriving stock (Eq, Show)


-- | 読めない欄をすべて集める。
type Fields f = Validation [FieldError f]


-- | 欄の値（前後の空白は除く）。欄がなければ 'Missing'。値の妥当性はドメインが判断する。
text :: Ord f => Form f -> f -> Fields f Text
text form key = maybe (failure [FieldError key Missing]) (ok . T.strip) (Map.lookup key form)


-- | 空なら省く欄。
optional :: Ord f => Form f -> f -> Fields f (Maybe Text)
optional form key = (\v -> if T.null v then Nothing else Just v) <$> text form key


-- | 読み取れなければ止める欄。空なら 'Missing'。
required :: Ord f => Form f -> f -> (Text -> Maybe a) -> FieldProblem -> Fields f a
required form key parse problem = case T.strip <$> Map.lookup key form of
    Just v
        | not (T.null v) -> maybe (failure [FieldError key problem]) ok (parse v)
    _ -> failure [FieldError key Missing]


-- | 空の欄も含めて読み取る欄（空の意味は読み取り側が決める）。
parsed :: Ord f => Form f -> f -> (Text -> Maybe a) -> FieldProblem -> Fields f a
parsed form key parse problem = case toEither (text form key) of
    Left errors -> failure errors
    Right raw -> maybe (failure [FieldError key problem]) ok (parse raw)


choice :: Ord f => Form f -> f -> [(Text, a)] -> Fields f a
choice form key table = required form key (`lookup` table) (NotOneOf (map fst table))


-- | 区切って並べた一つ以上の選択肢。空なら 'Missing'、表にない語が一つでもあれば 'NotOneOf'。
choices :: Ord f => Form f -> f -> [(Text, a)] -> Fields f (NonEmpty a)
choices form key table = required form key parse (NotOneOf (map fst table))
    where
        parse v = case traverse (`lookup` table) (filter (not . T.null) (map T.strip (T.split (== listSeparator) v))) of
            Just (x : xs) -> Just (x :| xs)
            _ -> Nothing


-- | 存在しない日（2 月 30 日など）は読み取れない。
date :: Ord f => Form f -> f -> Fields f Day
date form key = required form key (iso8601ParseM . T.unpack) NotADate


-- | 桁区切りのカンマを許す、符号のない整数（最小通貨単位）。
amount :: Ord f => Form f -> f -> Fields f Integer
amount form key = required form key readAmount NotAnAmount
    where
        readAmount t
            | not (T.null digits) && T.all isDigit digits = readMaybe (T.unpack digits)
            | otherwise = Nothing
            where
                digits = T.filter (/= digitSeparator) t


-- | 「はい」と読めない答えを同意として扱わない（J10 の明示的な要求など）。
yesNo :: [(Text, Bool)]
yesNo = yesNoTokens


showDay :: Day -> Text
showDay = T.show
