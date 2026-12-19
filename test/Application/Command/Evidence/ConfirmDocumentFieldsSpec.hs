-- | 証憑の記載事項の確認（FR-EVD-010, E6）。
module Application.Command.Evidence.ConfirmDocumentFieldsSpec (spec) where

import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Command.Env
import Application.Command.Evidence.ConfirmDocumentFields
import Application.Command.Evidence.RegisterEvidence (registerEvidence)
import Application.Port.Evidence.ConfirmDocumentFields
import Application.Port.Evidence.RegisterEvidence (RegisterEvidenceResponse (..))
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference
import Domain.Book
import Domain.Evidence (EvidenceId)
import Domain.Shared.Money (Currency (..), Money (..))
import Support.AppFixtures

import Domain.Evidence qualified as Evidence


-- | 証憑を 1 つ登録した帳簿、その正式な ID と表示用の ID。
withEvidence :: IO (BookState, EvidenceId, Text)
withEvidence = do
    s <- bookCreated
    c <- expectCommitted (registerEvidence (envOn 2) s (evidenceRequest 'a'))
    let
        shown = responseEvidence (committedResponse c)
    i <- expectResolved (resolveEvidence (bookEvidence (committedState c)) shown)
    pure (committedState c, i, shown)


request :: Text -> ConfirmDocumentFieldsRequest
request evidence =
    ConfirmDocumentFieldsRequest {
        cfEvidence = evidence
        , cfTransactionDate = Just (fromGregorian 2027 2 10)
        , cfIssueDate = Nothing
        , cfAmount = Just 110000
        , cfCounterpartyName = Just "機材商事"
        , cfIssuer = Just "  "
        , cfRecipient = Nothing
        , cfRegistrationNumber = Just "T1234567890123"
        , cfContent = Just "機材"
        , cfTaxBreakdown = Just [(1 / 10, 100000, 10000)]
        }


confirmed :: EvidenceId -> BookState -> IO Evidence.Evidence
confirmed i s = maybe (fail "evidence not found") pure (Evidence.findEvidence i (bookEvidence s))


spec :: Spec
spec = describe "confirmDocumentFields" $ do
    it "FR-EVD-010 records the values the user confirmed and answers with the evidence" $ do
        (s, i, shown) <- withEvidence
        c <- expectCommitted (confirmDocumentFields (envOn 3) s (request shown))
        e <- confirmed i (committedState c)
        ( Evidence.readField Evidence.dfAmount e
            , Evidence.readField Evidence.dfCounterpartyName e
            , Evidence.readField Evidence.dfRegistrationNumber e
            )
            `shouldBe` ( Evidence.ConfirmedValue (Money JPY 110000)
                       , Evidence.ConfirmedValue "機材商事"
                       , Evidence.ConfirmedValue "T1234567890123"
                       )
        responseConfirmedEvidence (committedResponse c)
            `shouldBe` displayEvidenceIn (bookEvidence (committedState c)) i
    it "treats a blank text as not written" $ do
        (s, i, shown) <- withEvidence
        c <- expectCommitted (confirmDocumentFields (envOn 3) s (request shown))
        e <- confirmed i (committedState c)
        Evidence.readField Evidence.dfIssuer e `shouldBe` Evidence.NotRecorded
    it "E6 keeps the earlier confirmation when the user corrects it" $ do
        (s, i, shown) <- withEvidence
        first <- expectCommitted (confirmDocumentFields (envOn 3) s (request shown))
        second <-
            expectCommitted
                (confirmDocumentFields (envOn 4) (committedState first) (request shown) {cfAmount = Just 121000})
        e <- confirmed i (committedState second)
        map Evidence.dfAmount (Evidence.fieldConfirmations e)
            `shouldBe` [Just (Money JPY 121000), Just (Money JPY 110000)]
    it "accepts a negative amount (a credit note)" $ do
        (s, i, shown) <- withEvidence
        c <- expectCommitted (confirmDocumentFields (envOn 3) s (request shown) {cfAmount = Just (-5500)})
        e <- confirmed i (committedState c)
        Evidence.readField Evidence.dfAmount e `shouldBe` Evidence.ConfirmedValue (Money JPY (-5500))
    it "rejects a confirmation with nothing written through the domain" $ do
        (s, _, shown) <- withEvidence
        confirmDocumentFields
            (envOn 3)
            s
            ( ConfirmDocumentFieldsRequest
                shown
                Nothing
                Nothing
                Nothing
                (Just " ")
                Nothing
                Nothing
                Nothing
                Nothing
                Nothing
            )
            `shouldSatisfy` isRejected
    it "rejects an unknown evidence before reaching the domain" $ do
        (s, _, _) <- withEvidence
        requestErrors (confirmDocumentFields (envOn 3) s (request "EVD-ffffffff"))
            `shouldBe` [UnknownReference "EVD-ffffffff"]
