-- | View の共通部分：操作の結果の知らせと、最下行の操作の案内。
module Interface.View.Notice
    ( drawNotice
    , drawFooter
    , blankLine
    , wrapLine
    )
where

import Brick.Types
    ( Location (..)
    , Size (..)
    , Widget (..)
    , availHeight
    , availWidth
    , getContext
    , render
    )
import Brick.Widgets.Core
    ( Padding (..)
    , emptyWidget
    , padTop
    , textWidth
    , translateLayer
    , txt
    , vBox
    , withAttr
    )
import Data.Text (Text)

import Data.Text qualified as T

import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.View.Name (Name)
import Interface.View.Theme (failedAttr, helpAttr, succeededAttr)


drawNotice :: Maybe Notice -> Widget Name
drawNotice = \case
    Just (Notice tone ls@(_ : _)) -> withAttr (toneAttr tone) (vBox (map wrapped ls))
    _ -> blankLine
    where
        toneAttr = \case
            Succeeded -> succeededAttr
            Failed -> failedAttr


{- | 知らせの 1 行を、画面の幅で折り返す。日本語の文や選択肢の一覧のように
空白のない長い行でも、右端で切れずに全文が読めるよう、表示幅で割る。
-}
wrapped :: Text -> Widget n
wrapped line = Widget Greedy Fixed $ do
    c <- getContext
    render (vBox (map txt (wrapLine (availWidth c) line)))


-- | 表示幅 @width@ で行を割る（全角は 2 桁）。幅が 1 以下なら割らない。
wrapLine :: Int -> Text -> [Text]
wrapLine width line
    | width <= 1 || textWidth line <= width = [line]
    | otherwise = go line
    where
        go rest
            | T.null rest = []
            | textWidth rest <= width = [rest]
            | otherwise =
                let
                    (chunk, rest') = splitAtWidth width rest
                in
                    chunk : go rest'
        splitAtWidth budget text = case T.uncons text of
            Nothing -> (text, T.empty)
            Just (ch, rest)
                | charWidth > budget && budget < width -> (T.empty, text)
                | otherwise ->
                    let
                        (chunk, rest') = splitAtWidth (budget - charWidth) rest
                    in
                        (T.cons ch chunk, rest')
                where
                    charWidth = textWidth (T.singleton ch)


-- | 操作の案内を、画面の最下行の左端に置くレイヤー（右下の通信の状態と同じ行）。
drawFooter :: Text -> Widget Name
drawFooter help =
    Widget Greedy Greedy $ do
        c <- getContext
        line <- render (withAttr helpAttr (txt help))
        render (translateLayer (Location (0, max 0 (availHeight c - 1))) (Widget Fixed Fixed (pure line)))


-- | 文字のない 1 行。
blankLine :: Widget n
blankLine = padTop (Pad 1) emptyWidget
