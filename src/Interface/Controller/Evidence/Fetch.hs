{- | コントローラー：原本の明示的な取得（@owl evidence fetch@、設計書 9.11.8）。
証憑と取得先の端末の ID を解決し、取得の実行は基盤層に任せる。hushway は知らない。
-}
module Interface.Controller.Evidence.Fetch
    ( runFetchEvidence
    )
where

import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.UUID.Types (UUID)

import Application.Port.Resolve.Reference (displayEvidenceIn, resolveEvidence)
import Domain.Book (bookEvidence)
import Domain.Membership (memberPeer)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.IdResolution (ResolutionResult (..), resolveId)
import Infrastructure.OpenBook
    ( FetchError (..)
    , KeyStore
    , fetchOriginal
    , openBook
    , openedRepository
    , openedState
    , peerMembers
    )
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (defaultActorName)
import Interface.Presenter.Book.Maintenance (Outcome)
import Interface.Presenter.Evidence.Fetch


{- | hushway の実行ファイル・鍵の置き場・この端末・帳簿・保存先・証憑・
取得先の端末・接続する相手の順。
-}
runFetchEvidence
    :: Language
    -> FilePath
    -> KeyStore
    -> UUID
    -> FilePath
    -> Maybe FilePath
    -> Text
    -> Maybe Text
    -> [Text]
    -> IO Outcome
runFetchEvidence lang exe keys peer book disk evidenceText fromText dials =
    openBook keys peer (declaredUser defaultActorName) book >>= \case
        Left err -> pure (presentFetchError lang (FetchStore err))
        Right session
            | isNothing (openedRepository session) ->
                pure (presentFetchError lang FetchNoBook)
            | otherwise -> case resolveEvidence (bookEvidence state) evidenceText of
                Left _ -> pure (presentFetchBadEvidence lang evidenceText)
                Right evidenceId -> case traverse resolvePeer fromText of
                    Left outcome -> pure outcome
                    Right from ->
                        fetchOriginal
                            exe
                            keys
                            peer
                            (declaredUser defaultActorName)
                            book
                            disk
                            evidenceId
                            from
                            dials
                            >>= pure . \case
                                Left err -> presentFetchError lang err
                                Right result ->
                                    presentFetchResult
                                        lang
                                        (displayEvidenceIn (bookEvidence state) evidenceId)
                                        result
            where
                state = openedState session
                members = let (_, _, found) = peerMembers session in found
                resolvePeer text = case resolveId text (map memberPeer members) of
                    Resolved target -> Right target
                    Ambiguous _ -> Left (presentFetchAmbiguousPeer lang text)
                    _ -> Left (presentFetchBadPeer lang text)
