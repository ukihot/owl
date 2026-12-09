{- | プレゼンター：マスタ画面（設計書 11.7、FR-MST-002、FR-MST-006）。
選んだタブの読み取りモデル（'Owl.Query.MasterView'）を表の行にする。
-}
module Owl.Interface.Presenter.Master.MasterList
    ( MasterScreen (..)
    , MasterRow (..)
    , presentMaster
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Owl.Domain.Book (BookState, bookChart, bookCounterparties, bookOffices)
import Owl.Domain.Book.Account (SubaccountRequirement (..))
import Owl.Interface.Catalog.Keys (hintLine, masterKeys)
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Catalog.Master.MasterList
import Owl.Interface.Controller.Keys (keyHints)
import Owl.Interface.Controller.Master.MasterList (MasterTab (..))
import Owl.Query.MasterView


-- | 表の行：会計要素などの見出しと、項目の行（列は見出しと同じ数）。
data MasterRow
    = SectionRow Text
    | ItemRow [Text]
    deriving stock (Eq, Show)


-- | 題・タブ（名前と選択中か）・列の見出し・行・空のときの案内・操作の案内。
data MasterScreen = MasterScreen
    { masterTitle :: Text
    , masterTabs :: [(Text, Bool)]
    , masterHeader :: [Text]
    , masterRows :: [MasterRow]
    , masterEmpty :: Maybe Text
    , masterHelp :: Text
    }
    deriving stock (Eq, Show)


presentMaster :: Language -> MasterTab -> BookState -> MasterScreen
presentMaster lang tab book =
    MasterScreen
        (say MasterTitle)
        [(say (TabName t), t == tab) | t <- [minBound .. maxBound]]
        (map say header)
        rows
        (if null rows then Just (say emptyText) else Nothing)
        (hintLine (keyHints (masterKeys lang)))
    where
        say = masterText lang
        (header, rows, emptyText) = case tab of
            OfficesTab ->
                ( [NameColumn, OpenedColumn, ClosedColumn, PrimaryColumn]
                , map officeCells (officeView (bookOffices book))
                , NoOfficesYet
                )
            AccountsTab ->
                ( [CodeColumn, NameColumn, KindColumn, SubaccountColumn, StatusColumn]
                , concatMap chartSection (chartView (bookChart book))
                , NoAccountsYet
                )
            CounterpartiesTab ->
                ( [NameColumn, KanaColumn, RegistrationColumn, RolesColumn, StatusColumn]
                , map counterpartyCells (counterpartyView (bookCounterparties book))
                , NoCounterpartiesYet
                )
            TemplatesTab -> ([], [], TemplatesUnavailable)
        status active = say (if active then ActiveStatus else InactiveStatus)
        orNone :: (a -> Text) -> Maybe a -> Text
        orNone = maybe (say NoValue)
        officeCells o =
            ItemRow
                [ officeRowName o
                , T.show (officeOpenedOn o)
                , orNone T.show (officeClosedOn o)
                , if officePrimary o then say PrimaryMark else mempty
                ]
        chartSection sec = SectionRow (say (ElementName (sectionElement sec))) : map chartCells (sectionRows sec)
        chartCells r =
            ItemRow
                [ indentBy (chartDepth r) (chartCode r)
                , chartName r
                , say kind
                , maybe mempty say requirement
                , status (chartActive r)
                ]
            where
                (kind, requirement) = case chartKind r of
                    SummaryAccount -> (SummaryKind, Nothing)
                    PostableAccount Required -> (PostableKind, Just SubaccountRequired)
                    PostableAccount Optional -> (PostableKind, Just SubaccountOptional)
                    SubaccountRow -> (SubaccountKind, Nothing)
        counterpartyCells c =
            ItemRow
                [ counterpartyRowName c
                , orNone id (counterpartyRowKana c)
                , orNone id (counterpartyRowRegistration c)
                , listed lang (map (say . RoleName) (counterpartyRowRoles c))
                , status (counterpartyRowActive c)
                ]
