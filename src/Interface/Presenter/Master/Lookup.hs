{- | プレゼンター：入力欄の候補とマスタの参照（FR-MST-007）。
読み取りモデル（'Query.MasterView' の suggest*）の項目を、欄に入れる値と表の行にする。
-}
module Interface.Presenter.Master.Lookup
    ( LookupItem (..)
    , LookupScreen (..)
    , presentLookup
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Resolve.Reference (displayOfficeIn)
import Domain.Book (BookState, bookChart, bookCounterparties, bookOffices)
import Interface.Catalog.Keys (hintLine, lookupKeys)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Master.Lookup (lookupTitle, noMatchText)
import Interface.Catalog.Master.MasterList (MasterText (..), masterText)
import Interface.Controller.Keys (keyHints)
import Interface.Controller.Master.Lookup (Lookup (..))
import Query.MasterView


-- | 欄に入れる値（科目のコード・取引先の名称・拠点の短縮 ID）と、表の行。
data LookupItem = LookupItem
    { itemValue :: Text
    , itemCells :: [Text]
    }
    deriving stock (Eq, Show)


data LookupScreen = LookupScreen
    { lookupTitleText :: Text
    , lookupHeader :: [Text]
    , lookupItems :: [LookupItem]
    , lookupEmpty :: Text
    , lookupHelp :: Text
    }
    deriving stock (Eq, Show)


-- | @typed@ から始まる項目（空なら全部）。
presentLookup :: Language -> Lookup -> Text -> BookState -> LookupScreen
presentLookup lang l typed book =
    LookupScreen
        (lookupTitle lang l)
        (map say header)
        items
        (noMatchText lang)
        (hintLine (keyHints (lookupKeys lang)))
    where
        say = masterText lang
        orNone = maybe (say NoValue) id
        account r = LookupItem (chartCode r) [chartCode r, chartName r]
        (header, items) = case l of
            PostableAccounts -> ([CodeColumn, NameColumn], map account (suggestAccounts typed (bookChart book)))
            SummaryAccounts -> ([CodeColumn, NameColumn], map account (suggestParents typed (bookChart book)))
            Counterparties ->
                ( [NameColumn, KanaColumn, RegistrationColumn]
                , [ LookupItem
                        (counterpartyRowName c)
                        [counterpartyRowName c, orNone (counterpartyRowKana c), orNone (counterpartyRowRegistration c)]
                  | c <- suggestCounterparties typed (bookCounterparties book)
                  ]
                )
            Offices ->
                ( [NameColumn, OpenedColumn]
                , [ LookupItem
                        (displayOfficeIn (bookOffices book) (officeRowId o))
                        [officeRowName o, T.show (officeOpenedOn o)]
                  | o <- suggestOffices typed (bookOffices book)
                  ]
                )
