{- | View：管理会計画面（設計書 6.24.5〜6.24.7）。

タブ・表（金額列は右寄せ）・達成率／構成比のメーター・
推移のスパークライン・予測区間の帯を、レトロ部品で描く。
-}
module Interface.View.Management.Budget
    ( drawManagement
    )
where

import Brick.Types (Widget)
import Brick.Widgets.Core (vBox)

import Interface.Preferences (Theme)
import Interface.Presenter.Management.Budget (ManagementScreen (..))
import Interface.View.Name (Name)
import Interface.View.Notice (blankLine)
import Interface.View.Retro
    ( dataTable
    , divider
    , emptyState
    , intervalBand
    , panel
    , ratioMeter
    , sectionHeading
    , sparkline
    , tabStrip
    )
import Interface.View.Theme (borderStyleFor)


drawManagement :: Theme -> ManagementScreen -> Widget Name
drawManagement theme screen =
    vBox
        [ tabStrip (msTabs screen)
        , panel (borderStyleFor theme) (msTitle screen) body
        , blankLine
        ]
    where
        style = borderStyleFor theme
        body = case msEmpty screen of
            Just empty -> emptyState empty
            Nothing ->
                vBox
                    ( [dataTable rightAligned (msHeader screen) (msRows screen)]
                        <> meterSection
                        <> sparkSection
                        <> bandSection
                    )
        rightAligned = [1 .. length (msHeader screen) - 1]
        meterSection
            | null (msMeters screen) = []
            | otherwise =
                [ divider style
                , vBox
                    [ ratioMeter label ratio
                    | (label, ratio) <- msMeters screen
                    ]
                ]
        sparkSection
            | null (msSparkline screen) = []
            | otherwise =
                [ divider style
                , sparkline (msSparkline screen)
                ]
        bandSection
            | null (msBands screen) = []
            | otherwise =
                let
                    scaleMin = minimum [lower | (lower, _, _) <- msBands screen]
                    scaleMax = maximum [upper | (_, _, upper) <- msBands screen]
                in
                    [ divider style
                    , sectionHeading style (msTitle screen)
                    , vBox
                        [ intervalBand 40 scaleMin scaleMax band
                        | band <- msBands screen
                        ]
                    ]
