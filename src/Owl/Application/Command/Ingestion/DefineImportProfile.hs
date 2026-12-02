-- | 取込プロファイルの定義（FR-IMP-007）。同じ名前で定義すると新しい版になり、過去の取込が使った版は変わらない。
module Owl.Application.Command.Ingestion.DefineImportProfile
    ( defineImportProfile
    )
where

import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))

import Data.Text qualified as T

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Ingestion.DefineImportProfile
import Owl.Application.Port.Resolve.Reference (displayProfile)
import Owl.Domain.Book (BookCommand (..), BookState, bookIngestion)
import Owl.Domain.Ingestion (IngestionCommand (..), ProfileRef (..), allProfiles)


defineImportProfile
    :: CommandEnv
    -> BookState
    -> DefineImportProfileRequest
    -> Either AppError (Committed DefineImportProfileResponse)
defineImportProfile env state request = do
    committed <-
        commitCommands
            env
            state
            (WriteIngestion (DefineImportProfile (dpName request) (dpProfile request)) :| [])
    -- 版は名前ごとの連番で、新しく定義した版が最新になる
    pure
        ( respond
            committed
            (DefineImportProfileResponse . foldMap displayProfile . latest . allProfiles . bookIngestion)
        )
    where
        name = T.strip (dpName request)
        latest = find (\(ProfileRef other _) -> other == name) . reverse
