-- | 探索検索の射影と候補の照合（FR-SRH-003・005・006・009、要件定義 8.31）。
module Query.ExploratorySearchSpec (spec) where

import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Application.Command.Env (Committed (..))
import Application.Command.Evidence.ConfirmDocumentFields (confirmDocumentFields)
import Application.Command.Evidence.RegisterEvidence (registerEvidence)
import Application.Command.Evidence.WithdrawEvidence (withdrawEvidence)
import Application.Command.Journal.ReverseJournal (reverseJournal)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Evidence.ConfirmDocumentFields (ConfirmDocumentFieldsRequest (..))
import Application.Port.Evidence.RegisterEvidence (RegisterEvidenceResponse (..))
import Application.Port.Evidence.WithdrawEvidence (WithdrawEvidenceRequest (..))
import Application.Port.Journal.ReverseJournal (ReverseJournalRequest (..))
import Application.Port.Resolve.Reference (resolveEntry, resolveEvidence)
import Application.Port.Transaction.RecordTransaction
import Domain.Book (BookState, applyEvent, bookEvidence, bookLedger)
import Domain.Event (DomainEvent (..))
import Domain.Shared.Id (Id (..))
import Query.ExploratorySearch
import Support.AppFixtures

import Domain.Evidence qualified as E


-- | 機材の購入を転記した帳簿と、その仕訳。
withPurchase :: IO (BookState, Text, DocumentKey)
withPurchase = do
    c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
    let
        shown = responseEntry (committedResponse c)
    e <- expectResolved (resolveEntry (bookLedger (committedState c)) shown)
    pure (committedState c, shown, JournalKey e)


-- | 証憑を 1 つ登録した帳簿と、その表示用の ID・正式な ID。
withEvidence :: IO (BookState, Text, DocumentKey)
withEvidence = do
    s <- bookCreated
    c <- expectCommitted (registerEvidence (envOn 2) s (evidenceRequest 'a'))
    let
        shown = responseEvidence (committedResponse c)
    i <- expectResolved (resolveEvidence (bookEvidence (committedState c)) shown)
    pure (committedState c, shown, EvidenceKey i)


confirm :: Text -> ConfirmDocumentFieldsRequest
confirm evidence =
    ConfirmDocumentFieldsRequest {
        cfEvidence = evidence
        , cfTransactionDate = Just (fromGregorian 2027 2 10)
        , cfIssueDate = Nothing
        , cfAmount = Just 110000
        , cfCounterpartyName = Just "機材商事"
        , cfIssuer = Just "ふくろう発行所"
        , cfRecipient = Nothing
        , cfRegistrationNumber = Just "T1234567890123"
        , cfContent = Just "機材"
        , cfTaxBreakdown = Just [(1 / 10, 100000, 10000)]
        }


keys :: BookState -> [DocumentKey]
keys = map documentKey . projectDocuments


doc :: Int -> Text -> SearchDocument
doc n = SearchDocument (JournalKey (Id (UUID.fromWords 0 0 0 (fromIntegral n))))


spec :: Spec
spec = do
    describe "projectDocuments" do
        it "projects nothing from an empty book" do
            s <- bookCreated
            projectDocuments s `shouldBe` []
        it "FR-SRH-003 projects an active entry as its description under its identifier" do
            (s, _, key) <- withPurchase
            case projectDocuments s of
                [d] -> do
                    documentKey d `shouldBe` key
                    documentText d `shouldSatisfy` T.isInfixOf "機材の購入"
                    case key of
                        JournalKey (Id u) -> documentId d `shouldBe` UUID.toText u
                        EvidenceKey _ -> expectationFailure "not a journal key"
                ds -> expectationFailure ("expected one document, got " <> show ds)
        it "FR-SRH-003 does not project a draft entry" do
            c <-
                expectCommitted . (\s -> recordTransaction (envOn 2) s purchase {rtPost = False}) =<< bookCreated
            keys (committedState c) `shouldBe` []
        it "FR-SRH-005 drops a reversed entry and does not project the reversal" do
            (s, shown, _) <- withPurchase
            r <-
                expectCommitted
                    (reverseJournal (envOn 3) s (ReverseJournalRequest shown (fromGregorian 2027 2 11) "金額の誤り" False))
            keys (committedState r) `shouldBe` []
        it "FR-SRH-003 does not project evidence whose fields are not confirmed" do
            (s, _, _) <- withEvidence
            keys s `shouldBe` []
        it "FR-SRH-003 does not project extracted values the user has not confirmed" do
            (s, _, EvidenceKey i) <- withEvidence
            let
                extracted =
                    E.noDocumentFields {E.dfCounterpartyName = Just "機材商事", E.dfIssuer = Just "ふくろう発行所"}
                s' = applyEvent s (EvidenceEvent (E.DocumentFieldsExtracted i extracted))
            E.readField E.dfCounterpartyName <$> E.findEvidence i (bookEvidence s')
                `shouldBe` Just (E.UnconfirmedValue "機材商事")
            keys s' `shouldBe` []
        it "FR-SRH-003 projects only the confirmed text fields of current evidence" do
            (s, shown, key) <- withEvidence
            c <- expectCommitted (confirmDocumentFields (envOn 3) s (confirm shown))
            case projectDocuments (committedState c) of
                [d] -> do
                    documentKey d `shouldBe` key
                    documentText d `shouldSatisfy` T.isInfixOf "機材商事"
                    documentText d `shouldSatisfy` T.isInfixOf "ふくろう発行所"
                    -- 金額・日付は射影しない（最小限）
                    documentText d `shouldNotSatisfy` T.isInfixOf "110000"
                ds -> expectationFailure ("expected one document, got " <> show ds)
        it "FR-SRH-005 does not project withdrawn evidence" do
            (s, shown, _) <- withEvidence
            c <- expectCommitted (confirmDocumentFields (envOn 3) s (confirm shown))
            w <-
                expectCommitted
                    (withdrawEvidence (envOn 4) (committedState c) (WithdrawEvidenceRequest shown "重複して登録"))
            keys (committedState w) `shouldBe` []
        it "FR-SRH-003 gives every document a distinct identifier" do
            (s, shown, _) <- withEvidence
            c <- expectCommitted (confirmDocumentFields (envOn 3) s (confirm shown))
            p <- expectCommitted (recordTransaction (envOn 4) (committedState c) purchase)
            let
                ids = map documentId (projectDocuments (committedState p))
            length ids `shouldBe` 2
            Set.size (Set.fromList ids) `shouldBe` 2

    describe "searchText" do
        it "FR-SRH-009 joins the parts and drops blank ones" do
            searchText ["機材", "  ", "購入"] `shouldBe` Just "機材\n購入"
        it "FR-SRH-009 leaves nothing for blank parts" do
            searchText ["", " \n\t "] `shouldBe` Nothing
            searchText [] `shouldBe` Nothing
        it "FR-SRH-009 turns control characters other than newline and tab into spaces" do
            searchText ["a\x07\&b\x1b\&c\td"] `shouldBe` Just "a b c\td"
        it "FR-SRH-009 cuts text over 64 KiB at a character boundary" do
            let
                long = T.replicate 30000 "あ" -- 90000 バイト
            case searchText [long] of
                Just t -> do
                    utf8Length t `shouldSatisfy` (<= maxDocumentBytes)
                    utf8Length t `shouldSatisfy` (> maxDocumentBytes - 3)
                    t `shouldSatisfy` T.all (== 'あ')
                Nothing -> expectationFailure "text was dropped"
        it "FR-SRH-009 keeps text of exactly 64 KiB" do
            let
                exact = T.replicate maxDocumentBytes "a"
            searchText [exact] `shouldBe` Just exact

    describe "mkExploreQuery" do
        it "FR-SRH-005 accepts text and a limit within range" do
            fmap (\q -> (queryText q, queryLimit q)) (mkExploreQuery "コピー用紙" 10) `shouldBe` Right ("コピー用紙", 10)
            queryLimit <$> mkExploreQuery "a" 1 `shouldBe` Right 1
            queryLimit <$> mkExploreQuery "a" maxLimit `shouldBe` Right maxLimit
        it "FR-SRH-005 rejects an empty or blank query" do
            mkExploreQuery "" 10 `shouldBe` Left EmptyQuery
            mkExploreQuery " \n\t" 10 `shouldBe` Left EmptyQuery
        it "FR-SRH-005 rejects a query over 4 KiB counted in bytes" do
            mkExploreQuery (T.replicate 1366 "あ") 10 `shouldBe` Left QueryTooLong
            queryLimit <$> mkExploreQuery (T.replicate 1365 "あ") 10 `shouldBe` Right 10
            queryLimit <$> mkExploreQuery (T.replicate maxQueryBytes "a") 10 `shouldBe` Right 10
            mkExploreQuery (T.replicate (maxQueryBytes + 1) "a") 10 `shouldBe` Left QueryTooLong
        it "FR-SRH-005 rejects control characters other than newline and tab" do
            mkExploreQuery "a\x07" 10 `shouldBe` Left QueryHasControlCharacter
            queryLimit <$> mkExploreQuery "a\nb\tc" 10 `shouldBe` Right 10
        it "FR-SRH-005 rejects a limit out of range" do
            mkExploreQuery "a" 0 `shouldBe` Left LimitOutOfRange
            mkExploreQuery "a" (-1) `shouldBe` Left LimitOutOfRange
            mkExploreQuery "a" (maxLimit + 1) `shouldBe` Left LimitOutOfRange
        it "FR-SRH-009 shows no part of the query in the error" do
            show (mkExploreQuery "秘密の取引先\x07" 10) `shouldNotSatisfy` T.isInfixOf "秘密" . T.pack

    describe "matchCandidates" do
        let
            docs = [doc 1 "機材", doc 2 "電気", doc 3 "飲食"]
        it "FR-SRH-005 keeps the candidates in the given order with their documents" do
            let
                view = matchCandidates docs [(documentId (doc 3 ""), 2.5), (documentId (doc 1 ""), 1.0)]
            exploreCovered view `shouldBe` 3
            map (\h -> (documentText (hitDocument h), hitScore h)) (exploreHits view)
                `shouldBe` [("飲食", 2.5), ("機材", 1.0)]
        it "FR-SRH-005 drops candidates that are not in the current book" do
            let
                view =
                    matchCandidates
                        docs
                        [(documentId (doc 9 ""), 3.0), (documentId (doc 2 ""), 1.0), ("not-an-id", 0.5)]
            map (documentText . hitDocument) (exploreHits view) `shouldBe` ["電気"]
        it "FR-SRH-005 drops a repeated candidate and keeps the first" do
            let
                view = matchCandidates docs [(documentId (doc 2 ""), 2.0), (documentId (doc 2 ""), 1.0)]
            map hitScore (exploreHits view) `shouldBe` [2.0]
        it "FR-SRH-006 drops candidates whose score is not finite" do
            let
                view =
                    matchCandidates
                        docs
                        [(documentId (doc 1 ""), 0 / 0), (documentId (doc 2 ""), 1 / 0), (documentId (doc 3 ""), 1.0)]
            map (documentText . hitDocument) (exploreHits view) `shouldBe` ["飲食"]
        it "answers nothing when there are no candidates or no documents" do
            exploreHits (matchCandidates docs []) `shouldBe` []
            matchCandidates [] [(documentId (doc 1 ""), 1.0)] `shouldBe` ExploreView 0 []


utf8Length :: Text -> Int
utf8Length = BS.length . TE.encodeUtf8
