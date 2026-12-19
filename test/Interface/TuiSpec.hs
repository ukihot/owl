-- | 入力欄の送信：コントローラー → ユースケース → 保存 → プレゼンター（UC-001, 要件 7.1）。
module Interface.TuiSpec (spec) where

import Brick.BChan (BChan, newBChan, readBChan)
import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (MVar, newMVar, putMVar)
import Control.Exception (bracket)
import Control.Monad (replicateM)
import Data.Foldable (traverse_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)
import System.FilePath ((</>))
import System.Timeout (timeout)
import Test.Hspec

import Data.UUID.Types qualified as UUID

import Domain.Book (bookChart, bookCounterparties, bookLedger)
import Domain.Shared.Actor (Actor (..), declaredUser)
import Domain.Shared.Id (Id (..))
import Infrastructure.OpenBook
import Interface.Catalog.Language (Language (..))
import Interface.Controller.Book.CreateBook (BookField (..), bookFields)
import Interface.Controller.Book.Recovery (RecoveryField (..), recoveryFields)
import Interface.Controller.Chart.AddSubaccount (AddSubaccountField (..), addSubaccountFields)
import Interface.Controller.Journal.ReverseJournal (ReversalField (..), reversalFields)
import Interface.Controller.Master.RegisterCounterparty
    ( RegisterCounterpartyField (..)
    , registerCounterpartyFields
    )
import Interface.Controller.Search.Explore (Indexer)
import Interface.Controller.Transaction.RecordTransaction
    ( TransactionField (..)
    , transactionFields
    )
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Tui
import Query.ExploratorySearch (DocumentKey (..), ExploreUnavailable (..), SearchDocument (..))
import Query.MasterView (counterpartyRowName, counterpartyView)
import Support.AppFixtures (filled, mentions, purchaseTyped)
import Support.Store (initializeTestBook, storedTxCount, testKeys, testPeer)
import Support.TempDir (withTempDir)

import Domain.Book.Account qualified as Account
import Domain.Ledger.Journal qualified as Journal


today :: Day
today = fromGregorian 2027 3 1


opened :: FilePath -> IO OpenBook
opened root = do
    initializeTestBook testPeer root
    openBook testKeys testPeer (declaredUser "owner") root >>= either (fail . show) pure


saved :: (Maybe OpenBook, Notice) -> IO OpenBook
saved = \case
    (Just s, Notice Succeeded _) -> pure s
    (_, n) -> fail ("expected a saved form, got " <> show n)


shopForm :: [(BookField, Text)]
shopForm =
    [ (BookNameField, "shop")
    , (EntityNameField, "x")
    , (OfficeNameField, "store")
    , (OfficeAddressField, "Tokyo")
    ]


-- | 鍵のまだない、空の帳簿のフォルダを開く。
unprepared :: FilePath -> IO OpenBook
unprepared root = openBook testKeys testPeer (declaredUser "owner") root >>= either (fail . show) pure


-- | 復旧コードの @n@ 番目（1 から）の語。
wordAt :: Int -> RecoveryCode -> Text
wordAt n code = mconcat (take 1 (drop (n - 1) (recoveryWords code)))


spec :: Spec
spec = indexingSpec >> submitSpec


document :: Int -> Text -> SearchDocument
document n = SearchDocument (JournalKey (Id (UUID.fromWords 0 0 0 (fromIntegral n))))


-- | 画面に届いた出来事（索引の準備に関わるものだけ）。
said :: TuiEvent -> String
said = \case
    Indexing n total -> "indexing " <> show n <> "/" <> show total
    Explorable documents _ -> "ready " <> show (length documents)
    Unexplorable why -> "unavailable " <> show why
    _ -> "other"


-- | 索引の準備のスレッドを動かし、@count@ 個の出来事を読む。
heard :: Indexer -> MVar [SearchDocument] -> Int -> IO [String]
heard indexer inbox count = do
    events <- newBChan 16
    bracket (forkIO (indexing indexer events inbox)) killThread \_ -> next events count


-- | 届いた出来事を @count@ 個読む。届かなければ待ち続けずに失敗する。
next :: BChan TuiEvent -> Int -> IO [String]
next events count =
    timeout 5000000 (replicateM count (said <$> readBChan events))
        >>= maybe (fail "the indexing thread went silent") pure


indexingSpec :: Spec
indexingSpec = describe "indexing" $ do
    let
        succeeding docs progress use = do
            traverse_ progress [1 .. length docs]
            use (const (pure (Right [])))
            pure (Right ())
    it "FR-SRH-013 shows progress, then hands out the search once it is ready" $ do
        inbox <- newMVar [document 1 "a", document 2 "b"]
        heard succeeding inbox 4 `shouldReturn` ["indexing 0/2", "indexing 1/2", "indexing 2/2", "ready 2"]
    it "FR-SRH-013 keeps the search open until a new projection arrives, then rebuilds the index" $ do
        inbox <- newMVar [document 1 "a"]
        events <- newBChan 16
        closed <- newIORef (0 :: Int)
        let
            counting docs progress use = succeeding docs progress use <* modifyIORef' closed (+ 1)
        bracket (forkIO (indexing counting events inbox)) killThread \_ -> do
            first <- next events 3
            threadDelay 50000
            readIORef closed `shouldReturn` 0
            putMVar inbox [document 1 "a", document 2 "b"]
            second <- next events 4
            (first, second)
                `shouldBe` ( ["indexing 0/1", "indexing 1/1", "ready 1"]
                           , ["indexing 0/2", "indexing 1/2", "indexing 2/2", "ready 2"]
                           )
    it "FR-SRH-007 reports an index that cannot be prepared, or a fault, without handing out the search" $ do
        inbox <- newMVar []
        heard (\_ _ _ -> pure (Left SearchMissing)) inbox 2
            `shouldReturn` ["indexing 0/0", "unavailable SearchMissing"]
        inbox' <- newMVar []
        heard (\_ _ _ -> ioError (userError "fault")) inbox' 2
            `shouldReturn` ["indexing 0/0", "unavailable SearchStopped"]


submitSpec :: Spec
submitSpec = describe "submit" $ do
    describe "9.8.5 FR-BOOK-001 the recovery code before the first book in a folder without keys" $ do
        it "shows 24 words once and creates the keys and the book only after words 6 and 19 match" $ withTempDir \root -> do
            s0 <- unprepared root
            openedRepository s0 `shouldBe` Nothing
            code <- newRecoveryCode
            length (recoveryWords code) `shouldBe` 24
            s1 <-
                saved
                    =<< submit
                        English
                        s0
                        (RecoveryForm code (filled (bookFields today) shopForm))
                        (filled recoveryFields [(SixthWord, wordAt 6 code), (NineteenthWord, " " <> wordAt 19 code)])
            openedRepository s1 `shouldSatisfy` isJust
            storedTxCount root `shouldReturn` 1
        it "creates the book in a folder that already holds other files" $ withTempDir \root -> do
            writeFile (root </> "notes.txt") "memo"
            s0 <- unprepared root
            code <- newRecoveryCode
            (next, shown) <-
                submit
                    English
                    s0
                    (RecoveryForm code (filled (bookFields today) shopForm))
                    (filled recoveryFields [(SixthWord, wordAt 6 code), (NineteenthWord, wordAt 19 code)])
            (fmap openedRepository next == Nothing, noticeTone shown) `shouldBe` (False, Succeeded)
        it "refuses to make new keys where a book already is, without touching it" $ withTempDir \root -> do
            s0 <- unprepared root
            code <- newRecoveryCode
            _ <-
                saved
                    =<< submit
                        English
                        s0
                        (RecoveryForm code (filled (bookFields today) shopForm))
                        (filled recoveryFields [(SixthWord, wordAt 6 code), (NineteenthWord, wordAt 19 code)])
            other <- newRecoveryCode
            either Just (const Nothing) <$> prepareBook s0 other `shouldReturn` Just (BookExists root)
            storedTxCount root `shouldReturn` 1
        it "refuses other words and creates neither keys nor a book" $ withTempDir \root -> do
            s0 <- unprepared root
            code <- newRecoveryCode
            let
                book = filled (bookFields today) shopForm
                attempt sixth nineteenth =
                    submit
                        English
                        s0
                        (RecoveryForm code book)
                        (filled recoveryFields [(SixthWord, sixth), (NineteenthWord, nineteenth)])
            -- 入れ替え・片方だけ・空・同じ語の 2 回
            traverse_
                ( \(a, b) -> do
                    (next, shown) <- attempt a b
                    (isJust next, noticeTone shown) `shouldBe` (False, Failed)
                )
                [ (wordAt 19 code, wordAt 6 code)
                , (wordAt 6 code, mempty)
                , (mempty, wordAt 19 code)
                , (mempty, mempty)
                , ("zzzz", wordAt 19 code)
                ]
            storedTxCount root `shouldReturn` 0
            fmap openedRepository <$> openBook testKeys testPeer (declaredUser "owner") root
                `shouldReturn` Right Nothing
    it "UC-001 7.1 creates a book and records a transaction from the forms, saving each" $ withTempDir \root -> do
        s0 <- opened root
        s1 <-
            saved
                =<< submit
                    English
                    s0
                    BookForm
                    ( filled
                        (bookFields today)
                        [ (BookNameField, "shop")
                        , (EntityNameField, "x")
                        , (OfficeNameField, "store")
                        , (OfficeAddressField, "Tokyo")
                        ]
                    )
        (next, shown) <- submit English s1 TransactionForm (filled (transactionFields today) purchaseTyped)
        s2 <- saved (next, shown)
        shown `shouldSatisfy` mentions "posted"
        length (Journal.findPostedEntries (bookLedger (openedState s2))) `shouldBe` 1
        storedTxCount root `shouldReturn` 2
    it "keeps the book unchanged and names the field when a field cannot be read" $ withTempDir \root -> do
        s0 <- opened root
        (next, shown) <-
            submit English s0 BookForm (filled (bookFields today) [(YearStartField, "someday")])
        (fmap openedTips next, noticeTone shown) `shouldBe` (Nothing, Failed)
        shown `shouldSatisfy` mentions "Year start"
        storedTxCount root `shouldReturn` 0
    it "keeps the book unchanged when the use case refuses" $ withTempDir \root -> do
        s0 <- opened root
        s1 <-
            saved
                =<< submit
                    English
                    s0
                    BookForm
                    ( filled
                        (bookFields today)
                        [ (BookNameField, "shop")
                        , (EntityNameField, "x")
                        , (OfficeNameField, "store")
                        , (OfficeAddressField, "Tokyo")
                        ]
                    )
        (next, shown) <-
            submit
                English
                s1
                ReversalForm
                (filled (reversalFields "JE-00000000" today) [(ReversalReasonField, "誤り")])
        (fmap openedTips next, noticeTone shown) `shouldBe` (Nothing, Failed)
        storedTxCount root `shouldReturn` 1
    it
        "FR-MST-008 AC-099 registers a counterparty and a sub-account from the master forms, then records a transaction with them"
        $ withTempDir \root -> do
            s0 <- opened root
            s1 <-
                saved
                    =<< submit
                        English
                        s0
                        BookForm
                        ( filled
                            (bookFields today)
                            [ (BookNameField, "shop")
                            , (EntityNameField, "x")
                            , (OfficeNameField, "store")
                            , (OfficeAddressField, "Tokyo")
                            ]
                        )
            s2 <-
                saved
                    =<< submit
                        Japanese
                        s1
                        RegisterCounterpartyForm
                        ( filled
                            registerCounterpartyFields
                            [(RegisterCounterpartyName, "機材商事"), (RegisterCounterpartyRoles, "supplier")]
                        )
            map counterpartyRowName (counterpartyView (bookCounterparties (openedState s2))) `shouldBe` ["機材商事"]
            (next, shown) <-
                submit
                    Japanese
                    s2
                    AddSubaccountForm
                    (filled (addSubaccountFields "1012") [(AddSubaccountCode, "01"), (AddSubaccountName, "みどり銀行")])
            s3 <- saved (next, shown)
            shown `shouldSatisfy` mentions "01"
            fmap
                (length . Account.subaccountsOf)
                (Account.findAccountByCode "1012" (bookChart (openedState s3)))
                `shouldBe` Just 1
            s4 <-
                saved
                    =<< submit
                        English
                        s3
                        TransactionForm
                        (filled (transactionFields today) (purchaseTyped <> [(CounterpartyField, "機材商事")]))
            length (Journal.findPostedEntries (bookLedger (openedState s4))) `shouldBe` 1
            storedTxCount root `shouldReturn` 4
