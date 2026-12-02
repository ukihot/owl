-- | 帳簿設定の変更（FR-BOOK-003）。理由とともに履歴に残る（B3）。
module Owl.Application.Command.Book.ChangeBookSetting
    ( changeBookSetting
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Book.ChangeBookSetting
import Owl.Application.Port.Resolve.Error (Resolving, resolved)
import Owl.Application.Port.Resolve.Value (resolveCurrency, resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookIdentity)
import Owl.Domain.Book.Settings (BookInput (..), BookSetting (..), Entity (..), bookContents)


changeBookSetting
    :: CommandEnv
    -> BookState
    -> ChangeBookSettingRequest
    -> Either AppError (Committed ChangeBookSettingResponse)
changeBookSetting env state request = do
    (setting, reason) <-
        requested
            ((,) <$> resolveSetting (csSetting request) <*> resolved (resolveReason "reason" (csReason request)))
    committed <- commitCommands env state (ChangeBookSetting setting reason :| [])
    pure
        (respond committed (ChangeBookSettingResponse . foldMap (bookName . bookContents) . bookIdentity))


resolveSetting :: BookSettingRequest -> Resolving BookSetting
resolveSetting = \case
    RenameBookTo name -> pure (RenameBook name)
    ChangeEntityTo name kind -> pure (ChangeEntity (Entity name kind))
    ChangeCurrencyTo code -> ChangeCurrency <$> resolved (resolveCurrency code)
    ChangeTimeZoneTo zone -> pure (ChangeTimeZone zone)
