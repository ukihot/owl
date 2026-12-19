{- | コントローラーの共通部分：仕訳辞書の入力欄の読み書き（FR-MST-005）。

明細は一つの欄に @科目:補助科目:dr|cr:金額:取引先@ の形で並べ、明細どうしは
@;@ で区切る。補助科目・金額・取引先は空にできる（金額が空の明細は記帳のときに入力する）。
補助科目を省くときは @科目:dr:金額@ でもよい。ここで止めるのは形として読めない入力だけで、
科目や取引先が使えるかはユースケースとドメインが判断する。
-}
module Interface.Controller.Master.JournalTemplateForm
    ( parseTemplateLines
    , formatTemplateLines
    , parseSearchTerms
    , formatSearchTerms
    , parseTemplateAmounts
    )
where

import Control.Monad (join)
import Data.Char (isDigit)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Application.Port.Resolve.Input (TemplateLineRequest (..))
import Domain.Book.Account (Side)
import Interface.Catalog.Token
    ( amountAssignmentSeparator
    , digitSeparator
    , listSeparator
    , sideTokens
    , spaceSeparator
    , templateFieldSeparator
    , templateLineSeparator
    , tokenOf
    )


-- | 明細の欄を読む。読めない明細が一つでもあれば 'Nothing'。
parseTemplateLines :: Text -> Maybe (NonEmpty TemplateLineRequest)
parseTemplateLines raw = case traverse parseLine segments of
    Just (line : rest) -> Just (line :| rest)
    _ -> Nothing
    where
        segments = filter (not . T.null) (map T.strip (T.split (== templateLineSeparator) raw))


parseLine :: Text -> Maybe TemplateLineRequest
parseLine raw = case map T.strip (T.split (== templateFieldSeparator) raw) of
    [account, side] -> line account Nothing side Nothing Nothing
    [account, second, third]
        | isSide second -> line account Nothing second (Just third) Nothing
        | otherwise -> line account (Just second) third Nothing Nothing
    [account, second, third, fourth]
        | isSide second -> line account Nothing second (Just third) (Just fourth)
        | otherwise -> line account (Just second) third (Just fourth) Nothing
    [account, subaccount, side, amount, counterparty] ->
        line account (Just subaccount) side (Just amount) (Just counterparty)
    _ -> Nothing
    where
        isSide = (`elem` map fst sideTokens)
        line account subaccount side amount counterparty
            | T.null account = Nothing
            | otherwise =
                TemplateLineRequest account (present subaccount) (present counterparty)
                    <$> lookup side sideTokens
                    <*> (join <$> traverse amountOf amount)
        present = (>>= \value -> if T.null value then Nothing else Just value)
        amountOf value
            | T.null value = Just Nothing
            | otherwise = Just <$> readDigits value


-- | 明細の初期値。取引先は表示形式の短縮 ID で渡す。
formatTemplateLines :: [(Text, Maybe Text, Side, Maybe Integer, Maybe Text)] -> Text
formatTemplateLines =
    T.intercalate (T.singleton templateLineSeparator <> spaceSeparator) . map formatLine
    where
        formatLine (account, subaccount, side, amount, counterparty) =
            T.intercalate
                (T.singleton templateFieldSeparator)
                [ account
                , maybe mempty id subaccount
                , tokenOf sideTokens side
                , maybe mempty T.show amount
                , maybe mempty id counterparty
                ]


parseSearchTerms :: Text -> [Text]
parseSearchTerms = filter (not . T.null) . map T.strip . T.split (== listSeparator)


formatSearchTerms :: [Text] -> Text
formatSearchTerms = T.intercalate (T.singleton listSeparator <> spaceSeparator)


-- | 展開の金額の欄：@明細番号=金額@ を区切って並べる。空なら金額の指定なし。
parseTemplateAmounts :: Text -> Maybe [(Int, Integer)]
parseTemplateAmounts raw
    | T.null (T.strip raw) = Just []
    | otherwise = traverse assignment segments
    where
        segments = filter (not . T.null) (map T.strip (T.split (== listSeparator) raw))
        assignment segment = case map T.strip (T.split (== amountAssignmentSeparator) segment) of
            [number, amount] -> (,) <$> readNumber number <*> readDigits amount
            _ -> Nothing
        readNumber value
            | not (T.null value) && T.all isDigit value = readMaybe (T.unpack value)
            | otherwise = Nothing


readDigits :: Text -> Maybe Integer
readDigits value
    | not (T.null digits) && T.all isDigit digits = readMaybe (T.unpack digits)
    | otherwise = Nothing
    where
        digits = T.filter (/= digitSeparator) value
