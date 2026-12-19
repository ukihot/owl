{- | View の共通部分：レトロおしゃれな再利用部品（brick 3.1）。

テーマごとの罫線（'Interface.View.Theme.borderStyleFor'：unicode・unicodeBold・
unicodeRounded・ascii）と属性を使い、バッジ・パネル・見出し・区切り・空状態・
ステータスバー・キー表示・タブ・カーソル行・進み具合のメーター・スピナーを
画面間でそろえる。文言と装飾記号はカタログから受け取り、ここには書かない
（UX-019）。端末が狭くても・色が使えなくても（Monochrome は ascii 罫線と
太さ・反転だけ）壊れない形にする。
-}
module Interface.View.Retro
    ( panel
    , badge
    , sectionHeading
    , divider
    , emptyState
    , statusBar
    , keyChip
    , tabStrip
    , cursorRow
    , progressMeter
    , meterRatio
    , spinnerFrame
    , spinner
    , helpOverlay
    , ratioMeter
    , sparkline
    , stackedBar
    , intervalBand
    , dataTable
    )
where

import Brick.Types (ViewportType (..), Widget)
import Brick.Widgets.Border (borderWithLabel, hBorder)
import Brick.Widgets.Border.Style (BorderStyle)
import Brick.Widgets.Center (centerLayer)
import Brick.Widgets.Core
    ( Padding (..)
    , emptyWidget
    , fill
    , hBox
    , hLimit
    , hLimitPercent
    , padLeft
    , padLeftRight
    , padRight
    , txt
    , vBox
    , vLimitPercent
    , viewport
    , withAttr
    , withBorderStyle
    , (<+>)
    )
import Brick.Widgets.ProgressBar (customProgressBar)
import Brick.Widgets.Table
    ( alignRight
    , columnBorders
    , renderTable
    , rowBorders
    , surroundingBorder
    , table
    )
import Data.Text (Text)

import Interface.Catalog.Retro
import Interface.View.Theme
    ( badgeAttr
    , chipAttr
    , cursorAttr
    , emptyAttr
    , headingAttr
    , panelAttr
    , progressAttr
    , selectedAttr
    , statusBarAttr
    , tabAttr
    )


-- | 罫線で囲んだパネル。題はバッジにして上辺に置く。
panel :: BorderStyle -> Text -> Widget n -> Widget n
panel style title body =
    withBorderStyle style
        $ withAttr panelAttr
        $ borderWithLabel (badge title) body


-- | 小さな札（画面名・版・状態など）。
badge :: Text -> Widget n
badge label =
    withAttr badgeAttr $
        hBox [txt badgeOpen, padLeftRight 1 (txt label), txt badgeClose]


-- | 区画の見出し：記号と題の右を罫線で埋める。
sectionHeading :: BorderStyle -> Text -> Widget n
sectionHeading style title =
    withAttr headingAttr $
        hBox
            [ txt headingMark
            , padRight (Pad 1) (txt title)
            , withBorderStyle style hBorder
            ]


-- | 横の区切り線（テーマの罫線で引く）。
divider :: BorderStyle -> Widget n
divider style = withAttr panelAttr (withBorderStyle style hBorder)


-- | 何もないときの表示。空白の画面に見せない。
emptyState :: Text -> Widget n
emptyState message =
    withAttr emptyAttr $
        vBox
            [ txt emptyMark
            , txt message <+> padRight Max emptyWidget
            ]


-- | 最下行のステータスバー：左に操作の案内、右に状態。
statusBar :: Text -> Text -> Widget n
statusBar left right =
    withAttr statusBarAttr $
        hBox
            [ padLeftRight 1 (txt left)
            , padLeft Max (padLeftRight 1 (txt right))
            ]


-- | キーの札と説明（ヘルプ画面で使う）。
keyChip :: Text -> Text -> Widget n
keyChip key description =
    hBox
        [ withAttr chipAttr (hBox [txt chipOpen, padLeftRight 1 (txt key), txt chipClose])
        , padLeft (Pad 1) (txt description)
        ]


-- | タブの並び。選んだタブは括弧と反転で示す。
tabStrip :: [(Text, Bool)] -> Widget n
tabStrip tabs = hBox (map tab tabs)
    where
        tab (name, chosen)
            | chosen =
                withAttr selectedAttr $
                    hBox [txt tabOpen, padLeftRight 1 (txt name), txt tabClose]
            | otherwise = withAttr tabAttr (padLeftRight 2 (txt name))


-- | 選んだ行にカーソルの記号を付け、選んでいない行と幅をそろえる。
cursorRow :: Bool -> Widget n -> Widget n
cursorRow chosen body
    | chosen = hBox [withAttr cursorAttr (txt cursorMark), withAttr selectedAttr body]
    | otherwise = hBox [txt cursorBlank, body]


{- | 進み具合のメーター（brick の ProgressBar をレトロな文字で）。
全体が分からなければ進んでいないものとして示し、終わったことにはしない。
-}
progressMeter :: Text -> Int -> Int -> Widget n
progressMeter label done total =
    hBox
        [ padRight (Pad 1) (txt label)
        , withAttr progressAttr $
            customProgressBar meterFull meterEmpty Nothing (meterRatio done total)
        ]


-- | 割合を 0..1 に収める。全体が 0 以下なら 0（不明を完了にしない）。
meterRatio :: Int -> Int -> Float
meterRatio done total
    | total <= 0 = 0
    | otherwise = max 0 (min 1 (fromIntegral done / fromIntegral total))


-- | 処理中のコマ。負のコマでも回る。
spinnerFrame :: Int -> Text
spinnerFrame frame = case drop (frame `mod` length spinnerFrames) spinnerFrames of
    glyph : _ -> glyph
    [] -> emptyMark


spinner :: Int -> Widget n
spinner = withAttr progressAttr . txt . spinnerFrame


{- | ヘルプの重ね表示：画面ごとのキー案内を札で並べる。
狭い端末では割合で収め、送って読めるようにする。
-}
helpOverlay
    :: (Ord n, Show n)
    => BorderStyle
    -> Text
    -> [(Text, [(Text, Text)])]
    -> Text
    -> Text
    -> n
    -> Widget n
helpOverlay style title sections closeKeys closeHint name =
    centerLayer
        $ hLimitPercent 90
        $ vLimitPercent 90
        $ panel style title
        $ viewport name Vertical
        $ vBox
            ( concatMap section sections
                <> [divider style, keyChip closeKeys closeHint]
            )
    where
        section (name', entries) =
            sectionHeading style name' : map (uncurry keyChip) entries


{- | 比率のメーター（予算達成率・配賦割合など）。
1を超える分は満ちた表示に丸める（超過の数値は呼び出し側が示す）。
負の比率は0として示す。
-}
ratioMeter :: Text -> Rational -> Widget n
ratioMeter label ratio =
    hBox
        [ padRight (Pad 1) (txt label)
        , withAttr progressAttr $
            customProgressBar meterFull meterEmpty Nothing (ratioFloat ratio)
        ]
    where
        ratioFloat r = max 0 (min 1 (fromRational r))


{- | 値の並びを1行のスパークラインにする（予測の推移など）。
最大値で正規化し、負値は最低の段に寄せる。空なら空状態の記号。
-}
sparkline :: [Double] -> Widget n
sparkline values = case values of
    [] -> txt emptyMark
    _ ->
        let
            peak = maximum (map abs values)
            level value
                | peak <= 0 = head barLevels
                | otherwise =
                    let
                        index =
                            max
                                0
                                ( min
                                    (length barLevels - 1)
                                    ( floor
                                        ( (value / peak * 0.5 + 0.5)
                                            * fromIntegral (length barLevels)
                                        )
                                    )
                                )
                    in
                        barLevels !! index
        in
            withAttr progressAttr (txt (foldMap level values))


{- | 構成比の積み上げ横棒（配賦先の割合など）。
幅は全体に対する割合で割り、合計が0なら空状態の記号。
-}
stackedBar :: Int -> [Rational] -> Widget n
stackedBar width shares
    | width <= 0 || total <= 0 = txt emptyMark
    | otherwise =
        hBox
            [ hLimit segmentWidth (fill meterFull)
            | share <- shares
            , let
                segmentWidth =
                    max 0 (round (fromRational (share / total) * fromIntegral width :: Double))
            , segmentWidth > 0
            ]
    where
        total = sum shares


{- | 予測区間の帯：下限から上限までを横棒で示し、中央値の位置に軸の記号を置く。
全体の範囲（scaleMin..scaleMax）に対する相対位置で描く。
-}
intervalBand :: Int -> Double -> Double -> (Double, Double, Double) -> Widget n
intervalBand width scaleMin scaleMax (lower, median, upper)
    | width <= 0 || scaleMax <= scaleMin = txt emptyMark
    | otherwise =
        let
            position value =
                max
                    0
                    ( min
                        (width - 1)
                        ( floor
                            ( (value - scaleMin)
                                / (scaleMax - scaleMin)
                                * fromIntegral width
                            )
                        )
                    )
            start = position lower
            end = position upper
            middle = position median
            cells =
                [ if i == middle
                    then axisMark
                    else
                        if i == start
                            then bandOpen
                            else
                                if i == end
                                    then bandClose
                                    else
                                        if start < i && i < end
                                            then fillText
                                            else spaceText
                | i <- [0 .. width - 1]
                ]
        in
            withAttr progressAttr (txt (foldMap id cells))


{- | 金額列を右寄せする表（brick の Table）。
右寄せする列の番号（0始まり）と、見出し・行のセルを受け取る。
行のセル数は見出しにそろえる。
-}
dataTable :: [Int] -> [Text] -> [[Text]] -> Widget n
dataTable rightAlignedColumns header rows =
    renderTable
        ( foldr
            alignRight
            ( surroundingBorder False
                . rowBorders False
                . columnBorders False
                $ table (headingRow : map bodyRow rows)
            )
            rightAlignedColumns
        )
    where
        columns = length header
        headingRow =
            take columns (map (withAttr headingAttr . padRight (Pad 2) . txt) header <> repeat (txt mempty))
        bodyRow cells =
            take columns (map (padRight (Pad 2) . txt) cells <> repeat (txt mempty))
