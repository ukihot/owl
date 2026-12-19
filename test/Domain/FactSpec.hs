module Domain.FactSpec (spec) where

import Control.Monad (foldM)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec hiding (context)
import Test.QuickCheck (checkCoverage, cover, elements, forAll)

import Domain.Fact
import Domain.Master.Counterparty
    ( CounterpartyCommand (..)
    , CounterpartyId
    , CounterpartyProblem (..)
    )
import Domain.Shared.Id
import Support.Fixtures


factA, factB, factC :: FactId
factA = mkId 501
factB = mkId 502
factC = mkId 503


observation :: Id 'KObservation
observation = mkId 511


recordLink, otherLink, thirdLink :: Id 'KLink
recordLink = mkId 521
otherLink = mkId 522
thirdLink = mkId 523


content :: FactKind -> FactContent
content kind =
    FactContent kind dates "機材" (Just supplier) (yen 8000) ["部品"] (Just "契約-01")
    where
        dates = FactDates (day 2027 4 12) (Just (day 2027 4 10)) (Just (day 2027 4 13)) Nothing Nothing


supplier, retired :: CounterpartyId
supplier = mkId 531
retired = mkId 532


context :: FactContext
context =
    FactContext
        (== observation)
        ( counterpartiesFrom
            [ RegisterCounterparty supplier supplierInput
            , RegisterCounterparty retired supplierInput
            , DeactivateCounterparty retired why
            ]
        )


-- | 取引先だけを変えた内容。
withParty :: Maybe CounterpartyId -> FactContent -> FactContent
withParty c x = x {counterparty = c}


run :: [FactCommand] -> (FactState -> Expectation) -> Expectation
run commands expect =
    case foldM step emptyFactState commands of
        Left errors -> expectationFailure ("fixture commands rejected: " <> show errors)
        Right state -> expect state
    where
        step state command = foldl' applyEvent state <$> decide context command state


defaultKnowledge :: KnowledgeInput
defaultKnowledge = KnowledgeInput (day 2027 4 12) Nothing


record :: FactId -> FactKind -> FactCommand
record i kind = RecordFact defaultKnowledge i AsConfirmed (Manual why) (content kind)


draft :: FactCommand
draft = RecordFact defaultKnowledge factA AsDraft (Manual why) (content Purchase)


spec :: Spec
spec = do
    describe "FR-HIS-013 Known Time" $ do
        let
            recorded = day 2027 4 12
            knowledge = KnowledgeInput recorded
        it "preserves declared, defaulted and retraction dates independently"
            $ run
                [ RecordFact (knowledge Nothing) factA AsDraft (Manual why) (content Sale)
                , EditDraftFact factA (content Return)
                , ConfirmFact factA
                , ReviseFact (knowledge (Just recorded)) factA AddsInformation (content Sale) why
                , RetractFact (knowledge (Just (day 2027 4 11))) factA why
                ]
            $ \state -> do
                fmap (fmap revisionKnownOn . factRevisions) (findFact factA state)
                    `shouldBe` Just (Declared recorded :| [DefaultedToRecordedDay recorded])
                fmap factStatus (findFact factA state) `shouldBe` Just (Retracted why (Declared (day 2027 4 11)))
        it "rejects future knowledge on recording, revision and retraction" $
            run [record factA Sale] $ \state -> do
                let
                    future = day 2027 4 13
                    input = knowledge (Just future)
                mapM_
                    (\cmd -> decide context cmd state `shouldRejectWith` FutureKnownOn future recorded)
                    [ RecordFact input factB AsConfirmed (Manual why) (content Sale)
                    , ReviseFact input factA CorrectsRecord (content Sale) why
                    , RetractFact input factA why
                    ]
    describe "F1 F2 F6 FR-EVT-001 FR-EVT-003 FR-EVT-006 FR-EVT-007" $ do
        it "FR-CHG-001 records the declared kind of each revision"
            $ run
                [ record factA Sale
                , ReviseFact defaultKnowledge factA AddsInformation (content Sale) why
                , ReviseFact defaultKnowledge factA CorrectsRecord (content Sale) why
                ]
            $ \state ->
                fmap (fmap revisionKind . factRevisions) (findFact factA state)
                    `shouldBe` Just (Just CorrectsRecord :| [Just AddsInformation, Nothing])
        it "retains manual origin, distinct dates and the ordered revisions with reasons"
            $ run
                [ draft
                , EditDraftFact factA (content Sale)
                , ConfirmFact factA
                , ReviseFact defaultKnowledge factA CorrectsRecord (content Return) (reason "訂正理由")
                ]
            $ \state -> do
                factOrigin <$> findFact factA state `shouldBe` Just (Manual why)
                fmap (fmap revisionContent . factRevisions) (findFact factA state)
                    `shouldBe` Just (content Return :| [content Sale])
                fmap (fmap revisionNumber . factRevisions) (findFact factA state)
                    `shouldBe` Just (2 :| [1])
                fmap (fmap revisionReason . factRevisions) (findFact factA state)
                    `shouldBe` Just (Just (reason "訂正理由") :| [Nothing])
                findRevision factA 1 state `shouldSatisfy` maybe False ((== content Sale) . revisionContent)
        it
            "keeps discarded identifiers unavailable and excludes drafts from active references after discard"
            $ run [draft, DiscardDraftFact factA]
            $ \state -> do
                findFact factA state `shouldBe` Nothing
                decide context (record factA Return) state `shouldRejectWith` DuplicateFactId factA
                decide context (ConfirmFact factA) state `shouldRejectWith` FactNotFound factA
        it "rejects editing, discarding and confirming a confirmed fact" $
            run [record factA Sale] $ \state ->
                mapM_
                    (\cmd -> decide context cmd state `shouldRejectWith` FactNotDraft factA)
                    [EditDraftFact factA (content Purchase), DiscardDraftFact factA, ConfirmFact factA]
        it "rejects revising and retracting a draft" $
            run [draft] $ \state ->
                mapM_
                    (\cmd -> decide context cmd state `shouldRejectWith` FactNotConfirmed factA)
                    [ ReviseFact defaultKnowledge factA CorrectsRecord (content Purchase) why
                    , RetractFact defaultKnowledge factA why
                    ]
        it "requires a known observation for an observed origin" $ do
            let
                missing = mkId 599
            decide
                context
                ( RecordFact
                    defaultKnowledge
                    factA
                    AsConfirmed
                    (Observed (observation :| [missing]))
                    (content Purchase)
                )
                emptyFactState
                `shouldRejectWith` ObservationNotFound missing
            run
                [RecordFact defaultKnowledge factA AsConfirmed (Observed (observation :| [])) (content Purchase)]
                $ \state ->
                    factOrigin <$> findFact factA state `shouldBe` Just (Observed (observation :| []))
        it "collects duplicate id and missing observation errors" $
            run [draft] $ \state -> do
                let
                    missing = mkId 599
                decide
                    context
                    (RecordFact defaultKnowledge factA AsConfirmed (Observed (missing :| [])) (content Purchase))
                    state
                    `shouldBe` Left [DuplicateFactId factA, ObservationNotFound missing]

    describe "F3 F4 F5 FR-EVT-008 FR-COR-010" $ do
        it "keeps a real return as a separate confirmed fact and a retraction as a reasoned status" $
            run [record factA Sale, record factB Return, RetractFact defaultKnowledge factA (reason "誤登録")] $ \state -> do
                factStatus <$> findFact factA state
                    `shouldBe` Just (Retracted (reason "誤登録") (DefaultedToRecordedDay (day 2027 4 12)))
                factStatus <$> findFact factB state `shouldBe` Just Confirmed
                findRevision factA 1 state `shouldSatisfy` maybe False ((== content Sale) . revisionContent)
                decide context (ReviseFact defaultKnowledge factA CorrectsRecord (content Sale) why) state
                    `shouldRejectWith` FactNotConfirmed factA
                decide context (RetractFact defaultKnowledge factA why) state
                    `shouldRejectWith` FactNotConfirmed factA

    describe "MS4 J13 FR-MST-004 事実の取引先" $ do
        it "有効な取引先を参照して記録できる" $
            run [record factA Purchase] \state ->
                fmap (counterparty . revisionContent . currentRevision) (findFact factA state)
                    `shouldBe` Just (Just supplier)
        it "未登録の取引先の参照を拒否する" $
            decide
                context
                ( RecordFact
                    defaultKnowledge
                    factA
                    AsConfirmed
                    (Manual why)
                    (withParty (Just (mkId 9)) (content Purchase))
                )
                emptyFactState
                `shouldRejectWith` FactCounterpartyUnavailable (mkId 9) UnknownCounterparty
        it "無効化した取引先の新しい参照を拒否する" $
            decide
                context
                ( RecordFact
                    defaultKnowledge
                    factA
                    AsConfirmed
                    (Manual why)
                    (withParty (Just retired) (content Purchase))
                )
                emptyFactState
                `shouldRejectWith` FactCounterpartyUnavailable retired InactiveCounterparty
        it "取引先のない事実は記録できる" $
            shouldAccept
                ( decide
                    context
                    (RecordFact defaultKnowledge factA AsConfirmed (Manual why) (withParty Nothing (content Purchase)))
                    emptyFactState
                )
        it "下書きの編集で取引先を無効なものに変えることを拒否する" $
            run [draft] \state ->
                decide context (EditDraftFact factA (withParty (Just retired) (content Purchase))) state
                    `shouldRejectWith` FactCounterpartyUnavailable retired InactiveCounterparty
        it "訂正で取引先を未登録のものに変えることを拒否する" $
            run [record factA Purchase] \state ->
                decide
                    context
                    (ReviseFact defaultKnowledge factA CorrectsRecord (withParty (Just (mkId 9)) (content Sale)) why)
                    state
                    `shouldRejectWith` FactCounterpartyUnavailable (mkId 9) UnknownCounterparty
        it "J13 訂正は、後で無効化した取引先の参照をそのまま引き継げる" $ do
            let
                earlier = FactContext (== observation) (counterpartiesFrom [RegisterCounterparty retired supplierInput])
                recorded =
                    foldl' applyEvent emptyFactState
                        <$> decide
                            earlier
                            ( RecordFact
                                defaultKnowledge
                                factA
                                AsConfirmed
                                (Manual why)
                                (withParty (Just retired) (content Purchase))
                            )
                            emptyFactState
            ( recorded
                    >>= decide
                        context
                        (ReviseFact defaultKnowledge factA CorrectsRecord (withParty (Just retired) (content Sale)) why)
                )
                `shouldSatisfy` either (const False) (not . null)

    describe "FR-EVT-005 FR-TRC-005 FR-TRC-006 FR-TRC-007" $ do
        let
            facts = [record factA Payment, record factB Purchase, record factC Receipt]
        let
            settles i from to = LinkFacts i from to Settles (Just (yen 8000))
        it "retains link amount and endpoints after revocation and permits a fresh link"
            $ run
                ( facts
                    <> [settles recordLink factA factB, RevokeFactLink recordLink why, settles otherLink factA factB]
                )
            $ \state -> do
                fmap
                    (\link -> (factLinkFrom link, factLinkTo link, factLinkAmount link, factLinkStatus link))
                    (findFactLink recordLink state)
                    `shouldBe` Just (factA, factB, Just (yen 8000), FactLinkRevokedStatus why)
                map factLinkId (activeFactLinks state) `shouldBe` [otherLink]
                decide context (RevokeFactLink recordLink why) state
                    `shouldRejectWith` FactLinkAlreadyRevoked recordLink
                decide context (settles recordLink factA factC) state
                    `shouldRejectWith` DuplicateFactLinkId recordLink
        it "rejects missing endpoints, self-links and repeated active pairs" $
            run (facts <> [settles recordLink factA factB]) $ \state -> do
                let
                    missing = mkId 599
                decide context (settles otherLink factA missing) state `shouldRejectWith` FactNotFound missing
                decide context (settles otherLink factA factA) state `shouldRejectWith` SelfFactLink factA
                decide context (settles otherLink factA factB) state
                    `shouldRejectWith` DuplicateFactRelation recordLink
        it "rejects a reverse duplicate for RelatedTo" $
            run (facts <> [LinkFacts recordLink factA factB RelatedTo Nothing]) $ \state ->
                decide context (LinkFacts otherLink factB factA RelatedTo Nothing) state
                    `shouldRejectWith` DuplicateFactRelation recordLink
        it "rejects a draft or retracted link endpoint and preserves established links on retraction" $
            run [draft, record factB Purchase] $ \state -> do
                decide context (settles recordLink factA factB) state `shouldRejectWith` FactNotConfirmed factA
                run
                    [ record factA Payment
                    , record factB Purchase
                    , settles recordLink factA factB
                    , RetractFact defaultKnowledge factA why
                    ]
                    $ \retracted -> do
                        map factLinkId (activeFactLinks retracted) `shouldBe` [recordLink]
                        decide context (settles otherLink factB factA) retracted `shouldRejectWith` FactNotConfirmed factA
                        decide context (RevokeFactLink otherLink why) retracted
                            `shouldRejectWith` FactLinkNotFound otherLink
        it "detects indirect cycles and accepts an acyclic settlement" $
            run (facts <> [settles recordLink factA factB, settles otherLink factB factC]) $ \state ->
                decide context (settles thirdLink factC factA) state `shouldRejectWith` CyclicSettlement factC factA
        it "FR-EVT-005 rejects cycles between contract amendments independently of settlements" $ do
            let
                modifies i from to = LinkFacts i from to Modifies Nothing
            run (facts <> [modifies recordLink factA factB, modifies otherLink factB factC]) $ \state -> do
                decide context (modifies thirdLink factC factA) state
                    `shouldRejectWith` CyclicModification factC factA
                decide context (modifies thirdLink factA factA) state `shouldRejectWith` SelfFactLink factA
                decide context (modifies thirdLink factA factB) state
                    `shouldRejectWith` DuplicateFactRelation recordLink
            run
                ( facts
                    <> [modifies recordLink factA factB, settles otherLink factB factC, modifies thirdLink factC factA]
                )
                $ \state ->
                    map factLinkKind (activeFactLinks state) `shouldMatchList` [Modifies, Settles, Modifies]
        it "exercises both valid and cyclic settlement links" $
            checkCoverage $
                forAll (elements [True, False]) $ \cyclic ->
                    cover 40 cyclic "cyclic" $
                        cover 40 (not cyclic) "acyclic" $
                            run (facts <> [settles recordLink factA factB]) $ \state ->
                                if cyclic
                                    then
                                        decide context (settles otherLink factB factA) state `shouldBe` Left [CyclicSettlement factB factA]
                                    else case decide context (settles otherLink factB factC) state of
                                        Right [FactsLinked link] -> factLinkTo link `shouldBe` factC
                                        result -> expectationFailure ("expected link event: " <> show result)
