{- | コントローラー：端末の登録・失効・ペアリング（@owl peer@）。
判断は基盤層とドメインにあり、ここは入力の受け取りと表示だけを行う。
-}
module Interface.Controller.Peer.Membership
    ( runPeers
    )
where

import Control.Exception (bracket)
import Data.Maybe (fromMaybe)
import Data.UUID.Types (UUID)
import System.IO (hFlush, hGetEcho, hIsTerminalDevice, hSetEcho, stderr, stdin, stdout)

import Data.ByteString.Char8 qualified as BS
import Data.Text qualified as T
import Data.Text.IO qualified as TIO

import Domain.Membership (memberPeer)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Id (Id (..), parseId)
import Domain.Shared.IdResolution (ResolutionResult (..), resolveId)
import Domain.Shared.Reason (mkReason)
import Infrastructure.OpenBook hiding (Malformed)
import Infrastructure.QrCode (renderQrCode)
import Interface.Catalog.Cli.Maintenance (recoveryCodeUnreadableText)
import Interface.Catalog.Cli.Peer
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (approvalTokens, defaultActorName, defaultPeerListen)
import Interface.Cli (PeerAction (..), SecretText (..))
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Presenter.Peer.Membership


-- | hushway の実行ファイル、鍵の置き場、この端末、帳簿のフォルダ。
runPeers
    :: Language -> FilePath -> KeyStore -> UUID -> FilePath -> PeerAction -> IO Outcome
runPeers lang exe keys peer book = \case
    InvitePeerAction listen address role -> do
        let
            listenText = fromMaybe defaultPeerListen listen
            addressText = fromMaybe listenText address
        case parsePeerAddress listenText of
            Nothing -> pure (Outcome (Notice Failed [badAddressText lang listenText]) 2)
            Just listenAddress -> withSession \session ->
                inviteAndWait
                    exe
                    session
                    listenAddress
                    addressText
                    role
                    ( \code -> do
                        TIO.hPutStrLn stdout (inviteCodeText lang code)
                        maybe (pure ()) (TIO.hPutStrLn stdout) (renderQrCode code)
                        TIO.hPutStrLn stdout (inviteWaitingText lang)
                        hFlush stdout
                    )
                    ( \fingerprint -> do
                        TIO.hPutStr stderr (inviteApproveText lang fingerprint)
                        hFlush stderr
                        answer <- TIO.getLine
                        pure (T.toLower (T.strip answer) `elem` approvalTokens)
                    )
                    >>= either
                        (pure . presentPeerError lang)
                        (pure . presentInviteJoined lang . snd)
    JoinPeerAction (SecretText code) -> case decodeInviteCode code of
        Nothing -> pure (Outcome (Notice Failed [badInviteCodeText lang]) 2)
        Just invite ->
            joinWithInvite
                exe
                keys
                peer
                book
                invite
                ( \fingerprint -> do
                    TIO.hPutStrLn stdout (joinFingerprintText lang fingerprint)
                    hFlush stdout
                )
                >>= either (pure . presentPeerError lang) (pure . presentJoined lang)
    ListPeersAction -> withMembers \org epoch members ->
        pure (presentMembers lang peer org epoch members)
    ShowPeerAction wanted -> withMembers \org epoch members -> case wanted of
        Nothing ->
            pure (presentMembers lang peer org epoch (filter (isOwn peer) members))
        Just text -> case resolvePeer text members of
            Left outcome -> pure outcome
            Right target ->
                pure
                    ( presentMembers
                        lang
                        peer
                        org
                        epoch
                        (filter ((== target) . memberPeer) members)
                    )
    ChangePeerRoleAction text role -> withSession \session ->
        case resolvePeer text (membersOf session) of
            Left outcome -> pure outcome
            Right target ->
                changePeerRole session target role
                    >>= either
                        (pure . presentPeerError lang)
                        (pure . presentRoleChanged lang target . snd)
    RevokePeerAction text reason -> withSession \session ->
        case resolvePeer text (membersOf session) of
            Left outcome -> pure outcome
            Right target -> case mkReason reason of
                Left _ -> pure (Outcome (Notice Failed [badReasonText lang]) 2)
                Right reason' -> do
                    code <- readRecovery lang
                    case code of
                        Left outcome -> pure outcome
                        Right recovery ->
                            revokeWithRotation session target reason' recovery
                                >>= either
                                    (pure . presentPeerError lang)
                                    (pure . presentRevoked lang target . snd)
    where
        withSession act =
            openBook keys peer (declaredUser defaultActorName) book
                >>= either (pure . presentPeerError lang . PeerStore) \session ->
                    ensureOrganization session
                        >>= either (pure . presentPeerError lang) act
        withMembers act = withSession \session ->
            let
                (org, epoch, members) = peerMembers session
            in
                act org epoch members
        membersOf session = let (_, _, members) = peerMembers session in members
        resolvePeer text members = case parseId text of
            Just target
                | target `elem` map memberPeer members -> Right target
            _ -> case resolveId text (map memberPeer members) of
                Resolved target -> Right target
                Ambiguous _ -> Left (Outcome (Notice Failed [peerAmbiguousText lang text]) 2)
                NotFound -> Left (Outcome (Notice Failed [peerNotFoundText lang text]) 1)
                TooShort -> Left (Outcome (Notice Failed [peerNotFoundText lang text]) 1)
                WrongKind _ -> Left (Outcome (Notice Failed [peerNotFoundText lang text]) 1)
                Malformed -> Left (Outcome (Notice Failed [peerNotFoundText lang text]) 1)
        isOwn own member = memberPeer member == Id own


readRecovery :: Language -> IO (Either Outcome RecoveryCode)
readRecovery lang = do
    terminal <- hIsTerminalDevice stdin
    if not terminal
        then pure (Left (Outcome (Notice Failed [terminalRequiredText lang]) 1))
        else do
            TIO.hPutStrLn stderr (recoveryPromptText lang)
            input <- bracket (hGetEcho stdin) (hSetEcho stdin) \_ -> do
                hSetEcho stdin False
                BS.hGetLine stdin
            pure case readRecoveryCode input of
                Left _ -> Left (Outcome (Notice Failed [recoveryCodeUnreadableText lang]) 1)
                Right code -> Right code
