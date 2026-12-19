{- | プレゼンター：マスタ画面（設計書 11.7、FR-MST-002、FR-MST-006）。
選んだタブの読み取りモデル（'Query.MasterView'）を表の行にする。
-}
module Interface.Presenter.Master.MasterList
    ( MasterScreen (..)
    , MasterRow (..)
    , MasterItem (..)
    , presentMaster
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Resolve.Reference
    ( displayCounterpartyIn
    , displayJournalTemplateIn
    , displayOfficeIn
    )
import Domain.Book (BookState, bookChart, bookCounterparties, bookJournalTemplates, bookOffices)
import Domain.Book.Account (SubaccountRequirement (..))
import Interface.Catalog.Keys (hintLine, masterKeys)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Master.MasterList
import Interface.Controller.Keys (keyHints)
import Interface.Controller.Master.JournalTemplateForm (formatTemplateLines)
import Interface.Controller.Master.MasterList (MasterTab (..))
import Query.MasterView


-- | 表の行：会計要素などの見出しと、項目の行（列は見出しと同じ数）。項目の行は、編集に使う項目を持つ。
data MasterRow
    = SectionRow Text
    | ItemRow MasterItem [Text]
    deriving stock (Eq, Show)


-- | 行の項目。拠点・取引先は短縮 ID（帳簿内で一意な表示形式）と一緒に持つ。
data MasterItem
    = OfficeItem Text OfficeRow
    | AccountItem ChartRow
    | CounterpartyItem Text CounterpartyRow
    | -- | 短縮 ID・行・明細の欄の初期値（取引先の表示形式を含む）
      TemplateItem Text JournalTemplateRow Text
    deriving stock (Eq, Show)


-- | 題・タブ（名前と選択中か）・列の見出し・行・空のときの案内・操作の案内。
data MasterScreen = MasterScreen {
    masterTitle :: Text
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
        (hintLine (keyHints (masterKeys lang tab)))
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
            TemplatesTab ->
                ( [NameColumn, SearchTermsColumn, DescriptionColumn, LinesColumn, StatusColumn]
                , map templateCells (journalTemplateView (bookChart book) (bookJournalTemplates book))
                , NoTemplatesYet
                )
        status active = say (if active then ActiveStatus else InactiveStatus)
        orNone :: (a -> Text) -> Maybe a -> Text
        orNone = maybe (say NoValue)
        officeCells o =
            ItemRow
                (OfficeItem (displayOfficeIn (bookOffices book) (officeRowId o)) o)
                [ officeRowName o
                , T.show (officeOpenedOn o)
                , orNone T.show (officeClosedOn o)
                , if officePrimary o then say PrimaryMark else mempty
                ]
        chartSection sec = SectionRow (say (ElementName (sectionElement sec))) : map chartCells (sectionRows sec)
        chartCells r =
            ItemRow
                (AccountItem r)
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
                (CounterpartyItem (displayCounterpartyIn (bookCounterparties book) (counterpartyRowId c)) c)
                [ counterpartyRowName c
                , orNone id (counterpartyRowKana c)
                , orNone id (counterpartyRowRegistration c)
                , listed lang (map (say . RoleName) (counterpartyRowRoles c))
                , status (counterpartyRowActive c)
                ]

        templateCells t =
            ItemRow
                ( TemplateItem
                    (displayJournalTemplateIn (bookJournalTemplates book) (journalTemplateRowId t))
                    t
                    ( formatTemplateLines
                        [ ( templateLineAccountCode line
                          , templateLineSubaccountCode line
                          , templateLineSide line
                          , templateLineAmount line
                          , displayCounterpartyIn (bookCounterparties book) <$> templateLineCounterparty line
                          )
                        | line <- journalTemplateRowLines t
                        ]
                    )
                )
                [ journalTemplateRowName t
                , listed lang (journalTemplateRowSearchTerms t)
                , journalTemplateRowDescription t
                , say (TemplateLineCount (length (journalTemplateRowLines t)))
                , status (journalTemplateRowActive t)
                ]
