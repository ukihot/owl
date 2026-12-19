module Domain.ActorSpec (spec) where

import Data.Either (isRight)
import Data.Foldable (foldlM)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime)
import Data.Word (Word8)
import Test.Hspec
import Test.QuickCheck (checkCoverage, cover, elements, forAll, listOf1, withNumTests)

import Data.ByteString qualified as BS
import Data.Text qualified as T

import Domain.Actor
import Domain.Actor.Assertion (PasskeyAssertion (..))
import Domain.Shared.Digest (Digest, HashPurpose (..), sha256Text)
import Domain.Shared.Epoch (Epoch (..), nextEpoch)
import Support.Fixtures (mkId, reason, shouldAccept, shouldRejectWith)


-- 固定の識別子と値 --------------------------------------------------------------

org, otherOrg :: OrganizationId
org = mkId 1
otherOrg = mkId 99


book :: BookId
book = mkId 2


peerA, peerB :: PeerId
peerA = mkId 3
peerB = mkId 4


alice, bob, carol :: ActorId
alice = mkId 10
bob = mkId 11
carol = mkId 12


credOf :: Word8 -> CredentialId
credOf n = maybe (error "fixture credential") id (mkCredentialId (BS.pack [0xC0, n]))


keyOf :: Word8 -> PasskeyPublicKey
keyOf n = maybe (error "fixture key") id (mkPasskeyPublicKey (BS.cons 0x04 (BS.replicate 64 n)))


newCred :: Word8 -> NewCredential
newCred n = NewCredential (credOf n) (keyOf n) "phone"


evidenceOf :: Word8 -> PasskeyEvidence
evidenceOf n = PasskeyEvidence (credOf n) "authData" "clientData" (BS.pack [0x30, n])


secret, otherSecret :: InvitationSecret
secret = maybe (error "fixture secret") id (mkInvitationSecret (BS.replicate 32 0x5A))
otherSecret = maybe (error "fixture secret") id (mkInvitationSecret (BS.replicate 32 0x5B))


t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 12 11) 36000


hours :: Double -> UTCTime
hours h = addUTCTime (realToFrac (h * 3600)) t0


txDigest :: Epoch -> Digest 'ApprovalPurpose
txDigest (Epoch n) = sha256Text ("tx-" <> T.show n)


proofDigest :: Digest 'CredentialProofPurpose
proofDigest = sha256Text "proof-of-this-tx"


-- | 基盤が検証した、と見なすパスキーの事実。
assertion :: OrganizationId -> Word8 -> Digest p -> PasskeyAssertion p
assertion o n d = PasskeyAssertion o (keyOf n) d True (evidenceOf n)


-- | UV のない事実。
unverified :: PasskeyAssertion p -> PasskeyAssertion p
unverified (PasskeyAssertion o k d _ ev) = PasskeyAssertion o k d False ev


-- | 登録と違う公開鍵で検証した事実。
signedWith :: PasskeyPublicKey -> PasskeyAssertion p -> PasskeyAssertion p
signedWith k (PasskeyAssertion o _ d uv ev) = PasskeyAssertion o k d uv ev


proofFor :: Word8 -> PasskeyAssertion 'CredentialProofPurpose
proofFor n = assertion org n proofDigest


-- 文脈と実行 ------------------------------------------------------------------

ctxAt :: Epoch -> ActorContext
ctxAt e =
    ActorContext {
        ctxBook = book
        , ctxPeer = peerA
        , ctxEpoch = e
        , ctxRecordedAt = t0
        , ctxApproval = Nothing
        , ctxRootSigned = False
        , ctxProofDigest = proofDigest
        , ctxProofs = []
        , ctxDraft = False
        }


withProof :: Word8 -> ActorContext -> ActorContext
withProof n c = c {ctxProofs = [proofFor n]}


-- | 承認を検証して文脈に載せる。検証に失敗したら承認なし。
approvedBy :: ActorRegistry -> ActorId -> Word8 -> ActorContext -> ActorContext
approvedBy reg a n c =
    c {
        ctxApproval =
            either
                (const Nothing)
                Just
                (verifyApproval reg (ctxEpoch c) (txDigest (ctxEpoch c)) a (assertion org n (txDigest (ctxEpoch c))))
        }


run :: ActorContext -> ActorCommand -> ActorRegistry -> Either [ActorError] ActorRegistry
run c cmd reg = foldl' (flip (applyEvent (ctxEpoch c))) reg <$> decide c cmd reg


-- | 一つずつ Epoch を進めて確定する。
runAll
    :: [(ActorRegistry -> ActorContext -> ActorContext, ActorCommand)] -> Either [ActorError] ActorRegistry
runAll = fmap snd . foldlM step (Epoch 0, emptyRegistry org)
    where
        step (e, reg) (prepare, cmd) = (nextEpoch e,) <$> run (prepare reg (ctxAt e)) cmd reg


plain :: ActorRegistry -> ActorContext -> ActorContext
plain _ = id


{- | Epoch 0：alice（Owner）を登録、1：alice の最初のパスキー 1、2：bob（Member）、3：bob の最初のパスキー 2。
Epoch 4 から、alice はパスキー 1、bob はパスキー 2 で承認できる。
-}
seeded :: Either [ActorError] ActorRegistry
seeded =
    runAll
        [ (plain, RegisterActor alice "Alice" Owner)
        , (const (withProof 1), AddCredential alice (newCred 1))
        , (plain, RegisterActor bob "Bob" Member)
        , (const (withProof 2), AddCredential bob (newCred 2))
        ]


-- | seeded に続き、Epoch 4 で方針を 'ApprovalRequired' にした（Epoch 5 から効く）。
required :: Either [ActorError] ActorRegistry
required = do
    reg <- seeded
    run (approvedBy reg alice 1 (ctxAt (Epoch 4))) (ChangeApprovalPolicy ApprovalRequired) reg


withRegistry :: Either [ActorError] ActorRegistry -> (ActorRegistry -> Expectation) -> Expectation
withRegistry built k = either (\es -> expectationFailure ("fixture rejected: " <> show es)) k built


e4, e5 :: Epoch
e4 = Epoch 4
e5 = Epoch 5


spec :: Spec
spec = do
    describe "verifyApproval（6.25.4）" $ do
        it "AU4 FR-ACT-004 有効な利用者のパスキーによる、この Tx への承認を受け付ける" $
            withRegistry seeded $ \reg ->
                (approvedRole <$> verifyApproval reg e4 (txDigest e4) alice (assertion org 1 (txDigest e4)))
                    `shouldBe` Right Owner

        it "AU3 FR-ACT-004 別の Tx への承認（チャレンジの違い）を拒否する" $
            withRegistry seeded $ \reg ->
                verifyApproval reg e4 (txDigest e4) alice (assertion org 1 (txDigest e5))
                    `shouldRejectWith` ApprovalInvalid OtherChallenge

        it "AU3 別の組織の RP ID で作られた承認を拒否する" $
            withRegistry seeded $ \reg ->
                verifyApproval reg e4 (txDigest e4) alice (assertion otherOrg 1 (txDigest e4))
                    `shouldRejectWith` ApprovalInvalid OtherOrganization

        it "AU3 UV のない承認を拒否する" $
            withRegistry seeded $ \reg ->
                verifyApproval reg e4 (txDigest e4) alice (unverified (assertion org 1 (txDigest e4)))
                    `shouldRejectWith` ApprovalInvalid UserNotVerified

        it "AU3 登録と違う公開鍵で検証した承認を拒否する" $
            withRegistry seeded $ \reg ->
                verifyApproval reg e4 (txDigest e4) alice (signedWith (keyOf 9) (assertion org 1 (txDigest e4)))
                    `shouldRejectWith` ApprovalInvalid KeyMismatch

        it "失敗をすべて集める（チャレンジと UV）" $
            withRegistry seeded $ \reg -> do
                let
                    result = verifyApproval reg e4 (txDigest e4) alice (unverified (assertion org 1 (txDigest e5)))
                result `shouldRejectWith` ApprovalInvalid OtherChallenge
                result `shouldRejectWith` ApprovalInvalid UserNotVerified

        it "AU4 未知のパスキーを拒否する" $
            withRegistry seeded $ \reg ->
                verifyApproval reg e4 (txDigest e4) alice (assertion org 7 (txDigest e4))
                    `shouldRejectWith` UnknownCredential (credOf 7)

        it "AU4 他の利用者のパスキーで、その利用者として承認できない" $
            withRegistry seeded $ \reg ->
                verifyApproval reg e4 (txDigest e4) alice (assertion org 2 (txDigest e4))
                    `shouldRejectWith` UnknownCredential (credOf 2)

        it "AU4 未登録の利用者を拒否する" $
            withRegistry seeded $ \reg ->
                verifyApproval reg e4 (txDigest e4) carol (assertion org 1 (txDigest e4))
                    `shouldRejectWith` UnknownActor carol

        it "AU4 登録より前の Epoch の Tx を、その利用者が承認できない" $
            withRegistry seeded $ \reg ->
                verifyApproval reg (Epoch 2) (txDigest (Epoch 2)) bob (assertion org 2 (txDigest (Epoch 2)))
                    `shouldRejectWith` UnknownActor bob

        it "AU12 FR-ACT-002 足した Tx の Epoch では、そのパスキーで承認できない（適用後の Epoch から使える）" $
            withRegistry seeded $ \reg -> do
                verifyApproval reg (Epoch 1) (txDigest (Epoch 1)) alice (assertion org 1 (txDigest (Epoch 1)))
                    `shouldRejectWith` UnknownCredential (credOf 1)
                verifyApproval reg (Epoch 2) (txDigest (Epoch 2)) alice (assertion org 1 (txDigest (Epoch 2)))
                    `shouldSatisfy` isRight

        it "AU4 停止の後の Epoch では拒否し、停止の前の Epoch で作られ遅れて届いた承認は受け入れる" $
            withRegistry (seeded >>= run (ctxAt e4) (RevokeCredential bob (credOf 2) (reason "紛失"))) $ \reg -> do
                verifyApproval reg e5 (txDigest e5) bob (assertion org 2 (txDigest e5))
                    `shouldRejectWith` RevokedCredential (credOf 2)
                verifyApproval reg e4 (txDigest e4) bob (assertion org 2 (txDigest e4)) `shouldSatisfy` isRight

        it "AU4 停止した利用者は、停止の後の Epoch で承認できない" $
            withRegistry (seeded >>= run (ctxAt e4) (RetireActor bob (reason "退職"))) $ \reg -> do
                verifyApproval reg e5 (txDigest e5) bob (assertion org 2 (txDigest e5))
                    `shouldRejectWith` RetiredActor bob
                verifyApproval reg e4 (txDigest e4) bob (assertion org 2 (txDigest e4)) `shouldSatisfy` isRight

    describe "authorizeOperation（6.25.5）" $ do
        it "FR-ACT-005 ApprovalOptional では承認なしで確定できる" $
            withRegistry seeded $ \reg ->
                authorizeOperation reg e4 Redaction Nothing `shouldBe` Right ()

        it "AU5 FR-ACT-005 ApprovalRequired で承認のない重要な操作を拒否する" $
            withRegistry required $ \reg ->
                mapM_
                    (\op -> authorizeOperation reg e5 op Nothing `shouldRejectWith` ApprovalMissing)
                    [minBound .. maxBound]

        it "AU5 方針の変更は、変更した Tx の次の Epoch から効く" $
            withRegistry required $ \reg ->
                authorizeOperation reg e4 Redaction Nothing `shouldBe` Right ()

        it "AU5 求める役割のない承認を拒否し、求める役割の承認を受け付ける" $
            withRegistry required $ \reg -> do
                let
                    member = approvedBy reg bob 2 (ctxAt e5)
                    owner = approvedBy reg alice 1 (ctxAt e5)
                authorizeOperation reg e5 Redaction (ctxApproval member) `shouldRejectWith` ApproverNotPermitted bob
                authorizeOperation reg e5 PeriodClosing (ctxApproval member) `shouldBe` Right ()
                mapM_
                    (\op -> authorizeOperation reg e5 op (ctxApproval owner) `shouldBe` Right ())
                    [minBound .. maxBound]

        it "AU3 別の Epoch で検証した承認を流用できない" $
            withRegistry required $ \reg ->
                authorizeOperation reg e5 Redaction (ctxApproval (approvedBy reg alice 1 (ctxAt e4)))
                    `shouldRejectWith` ApprovalInvalid OtherEpoch

        it "どの操作も Owner は行える" $
            all ((Owner `elem`) . requiredRoles) [minBound .. maxBound] `shouldBe` True

    describe "記録の主体（6.25.2・6.25.3）" $ do
        it "AU6 FR-ACT-003 主体の段は Declared < Registered < SignedIn < Approved" $
            do
                map
                    claimStrength
                    [Approved alice (evidenceOf 1), Declared "x", SignedIn alice (mkId 40), Registered alice]
                    `shouldBe` [ApprovedClaim, DeclaredClaim, SignedInClaim, RegisteredClaim]
                [DeclaredClaim, RegisteredClaim, SignedInClaim, ApprovedClaim] `shouldBe` [minBound .. maxBound]

        it "AU4 名乗りは受け付け、Registered は登録済みの利用者だけを受け付ける" $
            withRegistry seeded $ \reg -> do
                let
                    c = ClaimContext e4 peerA t0
                verifyClaim reg c (Declared "誰か") Nothing `shouldBe` Right ()
                verifyClaim reg c (Registered alice) Nothing `shouldBe` Right ()
                verifyClaim reg c (Registered carol) Nothing `shouldRejectWith` UnknownActor carol

        it "AU5 Approved は検証済みの承認がなければ受け付けない" $
            withRegistry seeded $ \reg ->
                verifyClaim reg (ClaimContext e4 peerA t0) (Approved alice (evidenceOf 1)) Nothing
                    `shouldRejectWith` ApprovalMissing

        it "AU3 Approved の利用者と、承認した利用者が違えば拒否する" $
            withRegistry seeded $ \reg ->
                verifyClaim
                    reg
                    (ClaimContext e4 peerA t0)
                    (Approved alice (evidenceOf 2))
                    (ctxApproval (approvedBy reg bob 2 (ctxAt e4)))
                    `shouldRejectWith` ApprovalInvalid OtherActor

    describe "サインイン（AU10・AU11、FR-ACT-010）" $ do
        let
            session = mkId 40
            terms e =
                SessionTerms {
                    termsSession = session
                    , termsActor = alice
                    , termsBook = book
                    , termsPeer = peerA
                    , termsStartedAt = t0
                    , termsExpiresAt = hours 8
                    , termsEpoch = e
                    }
            signIn t n = SignIn t (assertion org n (sessionDigest org t))
            signedIn = seeded >>= run (ctxAt e4) (signIn (terms e4) 1)
            claimAt e peer time = verifyClaim' (ClaimContext e peer time) (SignedIn alice session)
            verifyClaim' c cl reg = verifyClaim reg c cl Nothing

        it "AU10 サインインしたセッションで、同じ端末・期限内の Tx を受け付ける" $
            withRegistry signedIn $ \reg ->
                claimAt e5 peerA (hours 1) reg `shouldBe` Right ()

        it "AU10 別の端末の Tx を拒否する" $
            withRegistry signedIn $ \reg ->
                claimAt e5 peerB (hours 1) reg `shouldRejectWith` SessionInvalid SessionOtherPeer

        it "AU10 期限の外の Tx を拒否する（開始の前・期限の時刻ちょうど）" $
            withRegistry signedIn $ \reg -> do
                claimAt e5 peerA (hours (-1)) reg `shouldRejectWith` SessionInvalid SessionOutsidePeriod
                claimAt e5 peerA (hours 8) reg `shouldRejectWith` SessionInvalid SessionOutsidePeriod
                claimAt e5 peerA (hours 7.99) reg `shouldBe` Right ()

        it "AU10 祖先にないセッションを拒否する" $
            withRegistry seeded $ \reg ->
                claimAt e5 peerA (hours 1) reg `shouldRejectWith` SessionInvalid SessionUnknown

        it "AU10 他の利用者のセッションを名乗れない" $
            withRegistry signedIn $ \reg ->
                verifyClaim reg (ClaimContext e5 peerA (hours 1)) (SignedIn bob session) Nothing
                    `shouldRejectWith` SessionInvalid SessionOtherActor

        it "AU10 サインアウトの後のセッションを拒否する" $
            withRegistry (signedIn >>= run (ctxAt e5) (SignOut session)) $ \reg ->
                claimAt (Epoch 6) peerA (hours 2) reg `shouldRejectWith` SessionInvalid SessionEnded

        it "AU4 停止した利用者のセッションは、停止の後の Tx で無効になる" $
            withRegistry (signedIn >>= run (approvedBy' alice 1 e5) (RetireActor alice (reason "退職"))) $ \reg ->
                claimAt (Epoch 6) peerA (hours 2) reg `shouldRejectWith` RetiredActor alice

        it "AU11 サインイン中でも、承認がなければ重要な操作は確定しない" $
            withRegistry (required >>= run (ctxAt e5) (signIn (terms e5) 1)) $ \reg -> do
                claimAt (Epoch 6) peerA (hours 1) reg `shouldBe` Right ()
                authorizeOperation reg (Epoch 6) PeriodClosing Nothing `shouldRejectWith` ApprovalMissing

        it "AU10 セッションの条件が Tx と違えば拒否する（端末・帳簿・Epoch・開始）" $
            withRegistry seeded $ \reg -> do
                let
                    reject t = decide (ctxAt e4) (signIn t 1) reg `shouldRejectWith` SessionInvalid SessionTermsMismatch
                reject (terms e4) {termsPeer = peerB}
                reject (terms e4) {termsBook = mkId 77}
                reject (terms e5)
                reject (terms e4) {termsStartedAt = hours 1, termsExpiresAt = hours 2}

        it "AU10 期限が開始の前か、12 時間を超えるセッションを拒否する" $
            withRegistry seeded $ \reg -> do
                let
                    reject t = decide (ctxAt e4) (signIn t 1) reg `shouldRejectWith` SessionInvalid SessionPeriodInvalid
                    accept t = shouldAccept (decide (ctxAt e4) (signIn t 1) reg)
                reject (terms e4) {termsExpiresAt = t0}
                reject (terms e4) {termsExpiresAt = hours 12.01}
                accept (terms e4) {termsExpiresAt = hours 12}

        it "AU10 別のセッションの条件への署名を拒否する" $
            withRegistry seeded $ \reg ->
                decide
                    (ctxAt e4)
                    (SignIn (terms e4) (assertion org 1 (sessionDigest org (terms e4) {termsExpiresAt = hours 9})))
                    reg
                    `shouldRejectWith` ApprovalInvalid OtherChallenge

        it "AU10 停止したパスキーではサインインできない" $
            withRegistry (seeded >>= run (ctxAt e4) (RevokeCredential bob (credOf 2) (reason "紛失"))) $ \reg -> do
                let
                    t = (terms e5) {termsActor = bob}
                decide (ctxAt e5) (SignIn t (assertion org 2 (sessionDigest org t))) reg
                    `shouldRejectWith` RevokedCredential (credOf 2)

        it "同じセッション ID で二度サインインできない" $
            withRegistry signedIn $ \reg -> do
                let
                    t = terms e5
                decide (ctxAt e5) (SignIn t (assertion org 1 (sessionDigest org t))) reg
                    `shouldRejectWith` SessionAlreadyStarted session

        it "サインアウトは、同じ端末の、終わっていないセッションだけ" $
            withRegistry signedIn $ \reg -> do
                decide (ctxAt e5) {ctxPeer = peerB} (SignOut session) reg
                    `shouldRejectWith` SessionInvalid SessionOtherPeer
                decide (ctxAt e5) (SignOut (mkId 41)) reg `shouldRejectWith` SessionInvalid SessionUnknown
                either
                    (const (expectationFailure "signout"))
                    (\r -> decide (ctxAt (Epoch 6)) (SignOut session) r `shouldRejectWith` SessionInvalid SessionEnded)
                    (run (ctxAt e5) (SignOut session) reg)

        it "サインインの記録はセッションの条件と証拠を残す" $
            withRegistry signedIn $ \reg ->
                (sessionStart <$> findSession session reg) `shouldBe` Just (SessionStart (terms e4) (evidenceOf 1))

    describe "利用者の登録（6.25.7）" $ do
        it "FR-ACT-001 利用者を登録し、次の Epoch から役割を持つ" $
            withRegistry seeded $ \reg -> do
                (findActor bob reg >>= roleAt (Epoch 3)) `shouldBe` Just Member
                (findActor bob reg >>= roleAt (Epoch 2)) `shouldBe` Nothing

        it "同じ利用者を二度登録できない" $
            withRegistry seeded $ \reg ->
                decide (ctxAt e4) (RegisterActor bob "Bob" Member) reg `shouldRejectWith` ActorAlreadyRegistered bob

        it "空の名前を拒否する" $
            decide (ctxAt (Epoch 0)) (RegisterActor alice "  " Owner) (emptyRegistry org)
                `shouldRejectWith` EmptyActorName

        it "AU5 ApprovalRequired では、Owner の承認がなければ登録できない" $
            withRegistry required $ \reg -> do
                decide (ctxAt e5) (RegisterActor carol "Carol" Member) reg `shouldRejectWith` ApprovalMissing
                decide (approvedBy reg bob 2 (ctxAt e5)) (RegisterActor carol "Carol" Member) reg
                    `shouldRejectWith` ApproverNotPermitted bob
                shouldAccept (decide (approvedBy reg alice 1 (ctxAt e5)) (RegisterActor carol "Carol" Member) reg)

        it "AU8 停止した利用者を再び停止できず、役割も変えられない" $
            withRegistry (seeded >>= run (ctxAt e4) (RetireActor bob (reason "退職"))) $ \reg -> do
                decide (ctxAt e5) (RetireActor bob (reason "退職")) reg `shouldRejectWith` AlreadyRetired bob
                decide (ctxAt e5) (ChangeActorRole bob Owner) reg `shouldRejectWith` RetiredActor bob

        it "未登録の利用者の役割は変えられない" $
            withRegistry seeded $ \reg ->
                decide (ctxAt e4) (ChangeActorRole carol Owner) reg `shouldRejectWith` UnknownActor carol

        it "停止は理由とともに残り、過去の Epoch では有効なまま" $
            withRegistry (seeded >>= run (ctxAt e4) (RetireActor bob (reason "退職"))) $ \reg -> do
                (fmap fst . actorRetirement =<< findActor bob reg) `shouldBe` Just e5
                (isActorActiveAt e4 <$> findActor bob reg) `shouldBe` Just True
                (isActorActiveAt e5 <$> findActor bob reg) `shouldBe` Just False

    describe "方針と最後の Owner（AU1・AU2、FR-ACT-005）" $ do
        it "AU1 パスキーを持つ Owner がいなければ ApprovalRequired にできない" $ do
            let
                noKey = runAll [(plain, RegisterActor alice "Alice" Owner)]
            withRegistry noKey $ \reg ->
                decide (ctxAt (Epoch 1)) (ChangeApprovalPolicy ApprovalRequired) reg
                    `shouldRejectWith` LastOwnerCredential

        it "AU1 ApprovalOptional で最後の Owner の最後のパスキーを止めた後は、ApprovalRequired にできない" $
            withRegistry (seeded >>= run (ctxAt e4) (RevokeCredential alice (credOf 1) (reason "紛失"))) $ \reg -> do
                hasCredentialedOwnerAt e5 reg `shouldBe` False
                decide (approvedBy reg bob 2 (ctxAt e5)) (ChangeApprovalPolicy ApprovalRequired) reg
                    `shouldRejectWith` LastOwnerCredential
                decide (ctxAt e5) (ChangeApprovalPolicy ApprovalRequired) reg `shouldRejectWith` LastOwnerCredential
                policyAt e5 reg `shouldBe` ApprovalOptional

        it "AU1 パスキーを持つ Owner がいれば ApprovalRequired にできる" $
            withRegistry required $ \reg ->
                policyAt e5 reg `shouldBe` ApprovalRequired

        it "AU2 ApprovalRequired の間、最後の Owner の最後のパスキーを停止できない" $
            withRegistry required $ \reg ->
                decide (approvedBy reg alice 1 (ctxAt e5)) (RevokeCredential alice (credOf 1) (reason "紛失")) reg
                    `shouldRejectWith` LastOwnerCredential

        it "AU2 ApprovalRequired の間、最後の Owner を停止・降格できない" $
            withRegistry required $ \reg -> do
                decide (approvedBy reg alice 1 (ctxAt e5)) (RetireActor alice (reason "退職")) reg
                    `shouldRejectWith` LastOwnerCredential
                decide (approvedBy reg alice 1 (ctxAt e5)) (ChangeActorRole alice Member) reg
                    `shouldRejectWith` LastOwnerCredential

        it "AU2 パスキーを持つ Owner が別にいれば、Owner を降格できる" $
            withRegistry required $ \reg -> do
                let
                    promote = run (approvedBy reg alice 1 (ctxAt e5)) (ChangeActorRole bob Owner) reg
                withRegistry promote $ \reg' ->
                    shouldAccept
                        (decide (approvedBy reg' alice 1 (ctxAt (Epoch 6))) (ChangeActorRole alice Member) reg')

        it "FR-ACT-002 ApprovalOptional では最後のパスキーも停止できる" $
            withRegistry seeded $ \reg ->
                shouldAccept (decide (ctxAt e4) (RevokeCredential alice (credOf 1) (reason "紛失")) reg)

        it "AU8 停止したパスキーは再び停止できず、同じ credential を足し直せない" $
            withRegistry (seeded >>= run (ctxAt e4) (RevokeCredential bob (credOf 2) (reason "紛失"))) $ \reg -> do
                decide (ctxAt e5) (RevokeCredential bob (credOf 2) (reason "紛失")) reg
                    `shouldRejectWith` AlreadyRevoked (credOf 2)
                decide (withProof 2 (ctxAt e5)) (AddCredential bob (newCred 2)) reg
                    `shouldRejectWith` CredentialAlreadyRegistered (credOf 2)

        it "他の利用者のパスキーを、その利用者のものとして停止できない" $
            withRegistry seeded $ \reg ->
                decide (ctxAt e4) (RevokeCredential alice (credOf 2) (reason "紛失")) reg
                    `shouldRejectWith` UnknownCredential (credOf 2)

        it "AU2 性質：ApprovalRequired の下で受け付けた操作の後も、パスキーを持つ Owner が残る" $
            withNumTests 300 . checkCoverage $
                forAll (listOf1 (elements administration)) $ \ops ->
                    let
                        (_, _, accepted, rejected, held) = foldl' walk (e5, requiredOrEmpty, 0 :: Int, 0 :: Int, True) ops
                    in
                        cover 50 (accepted > 0) "受け付けた操作がある"
                            . cover 50 (rejected > 0) "拒否した操作がある"
                            $ held

    describe "パスキーの追加と所有の証明（AU12・AU13、FR-ACT-002）" $ do
        it "AU13 利用者の最初のパスキーは、ApprovalOptional なら承認なしに、端末の署名と所有の証明で足せる" $
            withRegistry (runAll [(plain, RegisterActor alice "Alice" Owner)]) $ \reg -> do
                let
                    added = decide (withProof 1 (ctxAt (Epoch 1))) (AddCredential alice (newCred 1)) reg
                added `shouldBe` Right [CredentialAdded alice (newCred 1)]
                withRegistry (run (withProof 1 (ctxAt (Epoch 1))) (AddCredential alice (newCred 1)) reg) $ \reg' -> do
                    (map credentialId . activeCredentialsAt (Epoch 1) <$> findActor alice reg') `shouldBe` Just []
                    (map credentialId . activeCredentialsAt (Epoch 2) <$> findActor alice reg')
                        `shouldBe` Just [credOf 1]

        it "AU12 所有の証明のないパスキーの追加を拒否する" $
            withRegistry (runAll [(plain, RegisterActor alice "Alice" Owner)]) $ \reg ->
                decide (ctxAt (Epoch 1)) (AddCredential alice (newCred 1)) reg
                    `shouldRejectWith` CredentialProofInvalid (credOf 1)

        it "AU12 別の公開鍵・別の Tx・別の組織・UV のない証明を拒否する" $
            withRegistry (runAll [(plain, RegisterActor alice "Alice" Owner)]) $ \reg -> do
                let
                    tryProof p = decide ((ctxAt (Epoch 1)) {ctxProofs = [p]}) (AddCredential alice (newCred 1)) reg
                tryProof (signedWith (keyOf 9) (proofFor 1)) `shouldRejectWith` CredentialProofInvalid (credOf 1)
                tryProof (assertion org 1 (sha256Text "another tx"))
                    `shouldRejectWith` CredentialProofInvalid (credOf 1)
                tryProof (assertion otherOrg 1 proofDigest) `shouldRejectWith` CredentialProofInvalid (credOf 1)
                tryProof (unverified (proofFor 1)) `shouldRejectWith` CredentialProofInvalid (credOf 1)
                tryProof (proofFor 2) `shouldRejectWith` CredentialProofInvalid (credOf 1)

        it "AU13 すでにパスキーを持つ利用者へ、権限なしにパスキーを足せない（ApprovalOptional でも）" $
            withRegistry seeded $ \reg ->
                decide (withProof 3 (ctxAt e4)) (AddCredential bob (newCred 3)) reg
                    `shouldRejectWith` CredentialAdditionNotAuthorized bob

        it "AU13 他の Member の承認では、他人にパスキーを足せない"
            $ withRegistry
                ( seeded
                    >>= run (ctxAt e4) (RegisterActor carol "Carol" Member)
                    >>= run (withProof 4 (ctxAt e5)) (AddCredential carol (newCred 4))
                )
            $ \reg ->
                decide (approvedBy reg carol 4 (withProof 3 (ctxAt (Epoch 6)))) (AddCredential bob (newCred 3)) reg
                    `shouldRejectWith` CredentialAdditionNotAuthorized bob

        it "AU13 本人の既存のパスキー、または Owner の承認があれば足せる" $
            withRegistry seeded $ \reg -> do
                shouldAccept
                    (decide (approvedBy reg bob 2 (withProof 3 (ctxAt e4))) (AddCredential bob (newCred 3)) reg)
                shouldAccept
                    (decide (approvedBy reg alice 1 (withProof 3 (ctxAt e4))) (AddCredential bob (newCred 3)) reg)

        it "AU12 足すパスキー自身の承認は権限にならない（自分を登録する Tx を認可できない）" $
            withRegistry seeded $ \reg -> do
                verifyApproval reg e4 (txDigest e4) bob (assertion org 3 (txDigest e4))
                    `shouldRejectWith` UnknownCredential (credOf 3)
                decide (approvedBy reg bob 3 (withProof 3 (ctxAt e4))) (AddCredential bob (newCred 3)) reg
                    `shouldRejectWith` CredentialAdditionNotAuthorized bob

        it "AU5 ApprovalRequired では、最初のパスキーでも承認なしに足せない" $
            withRegistry (required >>= run (approvedBy' alice 1 e5) (RegisterActor carol "Carol" Member)) $ \reg -> do
                decide (withProof 4 (ctxAt (Epoch 6))) (AddCredential carol (newCred 4)) reg
                    `shouldRejectWith` ApprovalMissing
                shouldAccept
                    ( decide
                        (approvedBy reg alice 1 (withProof 4 (ctxAt (Epoch 6))))
                        (AddCredential carol (newCred 4))
                        reg
                    )

        it "他の利用者が使っている credential は足せず、空のラベルを拒否する" $
            withRegistry seeded $ \reg -> do
                decide (approvedBy reg alice 1 (withProof 2 (ctxAt e4))) (AddCredential alice (newCred 2)) reg
                    `shouldRejectWith` CredentialAlreadyRegistered (credOf 2)
                decide
                    (approvedBy reg alice 1 (withProof 5 (ctxAt e4)))
                    (AddCredential alice (newCred 5) {newCredentialLabel = ""})
                    reg
                    `shouldRejectWith` EmptyCredentialLabel

        it "停止した利用者にパスキーを足せない" $
            withRegistry (seeded >>= run (ctxAt e4) (RetireActor bob (reason "退職"))) $ \reg ->
                decide (approvedBy reg alice 1 (withProof 3 (ctxAt e5))) (AddCredential bob (newCred 3)) reg
                    `shouldRejectWith` RetiredActor bob

    describe "招待による参加（AU9、FR-ACT-009）" $ do
        let
            invitation = mkId 60
            invite target expires = InviteActor invitation target (hashInvitationSecret secret) expires
            invited target = seeded >>= run (ctxAt e4) (invite target (hours 24))
            joinCtx n = withProof n ((ctxAt e5) {ctxRecordedAt = hours 1})

        it "AU9 新しい利用者として参加し、名前と役割は招待のとおりになる"
            $ withRegistry
                ( invited (NewActor "Carol" Member)
                    >>= run (joinCtx 4) (JoinActor invitation secret carol (newCred 4))
                )
            $ \reg -> do
                (actorName <$> findActor carol reg) `shouldBe` Just "Carol"
                (findActor carol reg >>= roleAt (Epoch 6)) `shouldBe` Just Member
                (map credentialId . activeCredentialsAt (Epoch 6) <$> findActor carol reg)
                    `shouldBe` Just [credOf 4]
                (isInvitationConsumed <$> findInvitation invitation reg) `shouldBe` Just True

        it "AU9 招待の記録に秘密そのものは残らない（ハッシュだけ）" $
            withRegistry (invited (NewActor "Carol" Member)) $ \reg ->
                (invitationSecretHash <$> findInvitation invitation reg)
                    `shouldBe` Just (hashInvitationSecret secret)

        it "AU13 招待なら、すでにパスキーを持つ利用者にも承認なしで足せる"
            $ withRegistry
                (invited (ExistingActor bob) >>= run (joinCtx 3) (JoinActor invitation secret bob (newCred 3)))
            $ \reg ->
                (map credentialId . activeCredentialsAt (Epoch 6) <$> findActor bob reg)
                    `shouldBe` Just [credOf 2, credOf 3]

        it "AU9 ApprovalRequired でも、権限は招待が示す"
            $ withRegistry
                (required >>= run (approvedBy' alice 1 e5) (invite (NewActor "Carol" Member) (hours 24)))
            $ \reg ->
                shouldAccept
                    ( decide
                        (withProof 4 ((ctxAt (Epoch 6)) {ctxRecordedAt = hours 1}))
                        (JoinActor invitation secret carol (newCred 4))
                        reg
                    )

        it "AU9 秘密の不一致・期限切れ・未知の招待を拒否する" $
            withRegistry (invited (NewActor "Carol" Member)) $ \reg -> do
                decide (joinCtx 4) (JoinActor invitation otherSecret carol (newCred 4)) reg
                    `shouldRejectWith` InvitationInvalid SecretMismatch
                decide ((joinCtx 4) {ctxRecordedAt = hours 24}) (JoinActor invitation secret carol (newCred 4)) reg
                    `shouldRejectWith` InvitationInvalid InvitationExpired
                decide (joinCtx 4) (JoinActor (mkId 61) secret carol (newCred 4)) reg
                    `shouldRejectWith` InvitationInvalid InvitationUnknown

        it "AU9 使用済みの招待で二度参加できない"
            $ withRegistry
                ( invited (NewActor "Carol" Member)
                    >>= run (joinCtx 4) (JoinActor invitation secret carol (newCred 4))
                )
            $ \reg ->
                decide ((joinCtx 5) {ctxEpoch = Epoch 6}) (JoinActor invitation secret (mkId 13) (newCred 5)) reg
                    `shouldRejectWith` InvitationInvalid InvitationConsumed

        it "AU9 参加する側は対象を変えられない（別の利用者へのパスキーの追加・既存の利用者として新規参加）" $ do
            withRegistry (invited (ExistingActor bob)) $ \reg ->
                decide (joinCtx 3) (JoinActor invitation secret alice (newCred 3)) reg
                    `shouldRejectWith` InvitationInvalid TargetMismatch
            withRegistry (invited (NewActor "Carol" Member)) $ \reg ->
                decide (joinCtx 3) (JoinActor invitation secret bob (newCred 3)) reg
                    `shouldRejectWith` ActorAlreadyRegistered bob

        it "AU12 招待による参加も所有の証明を求める" $
            withRegistry (invited (NewActor "Carol" Member)) $ \reg ->
                decide ((joinCtx 4) {ctxProofs = []}) (JoinActor invitation secret carol (newCred 4)) reg
                    `shouldRejectWith` CredentialProofInvalid (credOf 4)

        it "AU9 期限が発行の前か、24 時間を超える招待を発行できない" $
            withRegistry seeded $ \reg -> do
                decide (ctxAt e4) (invite (NewActor "Carol" Member) t0) reg
                    `shouldRejectWith` InvitationInvalid InvitationPeriodInvalid
                decide (ctxAt e4) (invite (NewActor "Carol" Member) (hours 24.01)) reg
                    `shouldRejectWith` InvitationInvalid InvitationPeriodInvalid

        it "AU5 ApprovalRequired では、招待の発行に Owner の承認を求める" $
            withRegistry required $ \reg -> do
                decide (ctxAt e5) (invite (NewActor "Carol" Member) (hours 24)) reg
                    `shouldRejectWith` ApprovalMissing
                decide (approvedBy reg bob 2 (ctxAt e5)) (invite (NewActor "Carol" Member) (hours 24)) reg
                    `shouldRejectWith` ApproverNotPermitted bob

        it "同じ招待 ID を二度発行できず、停止した利用者への招待・空の名前を拒否する" $
            withRegistry (invited (NewActor "Carol" Member) >>= run (ctxAt e5) (RetireActor bob (reason "退職"))) $ \reg -> do
                let
                    at6 = ctxAt (Epoch 6)
                decide at6 (invite (NewActor "Dave" Member) (hours 24)) reg
                    `shouldRejectWith` InvitationAlreadyIssued invitation
                decide at6 (InviteActor (mkId 62) (ExistingActor bob) (hashInvitationSecret secret) (hours 24)) reg
                    `shouldRejectWith` RetiredActor bob
                decide at6 (InviteActor (mkId 63) (NewActor "" Member) (hashInvitationSecret secret) (hours 24)) reg
                    `shouldRejectWith` EmptyActorName

    describe "復旧（AU7、FR-ACT-007）" $ do
        it "AU7 Organization Root 鍵の署名がなければ、パスキーを初期化できない" $
            withRegistry required $ \reg ->
                decide (withProof 8 (ctxAt e5)) (RecoverOwner alice (newCred 8)) reg
                    `shouldRejectWith` RecoveryNotAuthorized

        it "AU7 Root 鍵の署名で、古いパスキーを止めて新しいパスキーを足す（承認なしで）"
            $ withRegistry
                (required >>= run ((withProof 8 (ctxAt e5)) {ctxRootSigned = True}) (RecoverOwner alice (newCred 8)))
            $ \reg -> do
                (map credentialId . activeCredentialsAt (Epoch 6) <$> findActor alice reg)
                    `shouldBe` Just [credOf 8]
                (map credentialRevocation . findCredentials <$> findActor alice reg)
                    `shouldBe` Just [Just (Epoch 6, ResetByRecovery), Nothing]

        it "AU7 復旧は Owner だけで、所有の証明を求める" $
            withRegistry required $ \reg -> do
                decide ((withProof 8 (ctxAt e5)) {ctxRootSigned = True}) (RecoverOwner bob (newCred 8)) reg
                    `shouldRejectWith` RecoveryNotAuthorized
                decide ((ctxAt e5) {ctxRootSigned = True}) (RecoverOwner alice (newCred 8)) reg
                    `shouldRejectWith` CredentialProofInvalid (credOf 8)
    where
        approvedBy' a n e = either (const (ctxAt e)) (\reg -> approvedBy reg a n (ctxAt e)) required
        requiredOrEmpty = either (const (emptyRegistry org)) id required
        administration =
            [ RevokeCredential alice (credOf 1) (reason "紛失")
            , RetireActor alice (reason "退職")
            , ChangeActorRole alice Member
            , ChangeActorRole bob Owner
            , RevokeCredential bob (credOf 2) (reason "紛失")
            , RetireActor bob (reason "退職")
            , ChangeApprovalPolicy ApprovalOptional
            , ChangeApprovalPolicy ApprovalRequired
            ]
        approverOf reg e =
            case [ a
                 | a <- [alice, bob]
                 , isRight (verifyApproval reg e (txDigest e) a (assertion org (credNo a) (txDigest e)))
                 ] of
                a : _ -> a
                [] -> alice
        credNo a = if a == alice then 1 else 2
        applyOp (e, reg) cmd =
            let
                a = approverOf reg e
            in
                (nextEpoch e,) <$> run (approvedBy reg a (credNo a) (ctxAt e)) cmd reg
        walk (e, reg, accepted, rejected, held) cmd = case applyOp (e, reg) cmd of
            Right (e', reg') ->
                ( e'
                , reg'
                , accepted + 1
                , rejected
                , held && (policyAt e' reg' == ApprovalOptional || hasCredentialedOwnerAt e' reg')
                )
            Left _ -> (e, reg, accepted, rejected + 1, held)
