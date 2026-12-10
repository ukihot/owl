-- | 帳簿設定の変更（FR-BOOK-003）。理由とともに履歴に残る（B3）。
module Application.Command.Book.ChangeBookSetting
    ( changeBookSetting
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Book.ChangeBookSetting
import Application.Port.Resolve.Error (Resolving, resolved)
import Application.Port.Resolve.Value (resolveCurrency, resolveReason)
import Domain.Book (BookCommand (..), BookState, bookIdentity)
import Domain.Book.Settings (BookInput (..), BookSetting (..), Entity (..), bookContents)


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
