{- | 実行時間とメモリの計測（tasty-bench。CLAUDE.md 8 の REFACTOR）。

テストで使う履歴（全種類のイベントを生む 'richHistory'、12 か月の締め）と、件数を増やした入力で、
ユースケース・再生・符号化・読み取りモデル・規則の選択・IPC の符号化を測る。
件数を増やす計測は、計算量の悪化（二乗になるなど）を見つけるためのもの。

使い方は justfile（@just bench@・@just bench-save@・@just bench-compare@）。
-}
module Main (main) where

import Data.Data (Data, gmapQ)
import Data.Foldable (toList)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.UUID.Types (UUID, fromWords)
import Test.Tasty.Bench

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T

import Owl.Application.Command.Book.CreateBook (createBook)
import Owl.Application.Command.Transaction.RecordTransaction (recordTransaction)
import Owl.Domain.Book (TxHeader (..), bookLedger)
import Owl.Domain.Book.Transaction (linearize)
import Owl.Domain.Event (DomainEvent)
import Owl.Domain.Ledger.JournalEntry (LedgerState, findPostedEntries, lineIds)
import Owl.Domain.LegalRule
import Owl.Domain.Shared.Actor (Actor (..))
import Owl.Domain.Shared.ContentHash (hashContent)
import Owl.Domain.Shared.Id (Id (..))
import Owl.Infrastructure.Codec (decodeTx, encodeTx)
import Owl.Infrastructure.Ipc.Message (ToEngine (..), encodeToEngine, parseAddress, renderAddress)
import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Presenter.Journal.JournalList (presentJournal)
import Owl.Interface.Presenter.LegalRule.Review (presentRuleBasis)
import Owl.Query.History (RecordedAt (..), asRecordedAt, knowledgeAt)
import Owl.Query.JournalView (journalView)
import Owl.Query.OpenItemView (emptyOpenItemProjection)
import Support.AppFixtures (createRequest, purchase)
import Support.History

import Owl.Domain.Evidence qualified as Evidence
import Owl.Query.OpenItemView qualified as OpenItems


-- | 結果を最後まで評価する。帳簿の型はどれも 'Data' を導出しているので、'NFData' を足さずに済む。
deepForce :: Data a => a -> ()
deepForce x = x `seq` foldr seq () (gmapQ deepForce x)


-- | 取引を @n@ 件記録した帳簿の履歴。
transactions :: Int -> IO History
transactions n = recording \r -> do
    _ <- commit r "create book" \e s -> createBook e s createRequest
    mapM_ (\i -> commit r ("transaction " <> show i) \e s -> recordTransaction e s purchase) [1 .. n]


-- | 内容の違う証憑を @n@ 件取得した状態（重複の検査は件数に比例する）。
acquired :: Int -> Evidence.EvidenceState
acquired n = foldl' step Evidence.emptyEvidenceState [1 .. n]
    where
        step s i = either (const s) (foldl' Evidence.applyEvent s) (Evidence.decide ctx (command i) s)
        ctx = Evidence.EvidenceContext (const False) (\_ _ -> Nothing)
        command i =
            Evidence.AcquireEvidence
                (Id (uuidOf i))
                Evidence.EvidenceInput
                    { Evidence.eiArtifact = Id (uuidOf (i + n))
                    , Evidence.eiHash = hashContent (BC.pack (show i))
                    , Evidence.eiSize = 1024
                    , Evidence.eiMediaType = "application/pdf"
                    , Evidence.eiOriginalName = "invoice.pdf"
                    , Evidence.eiAcquisition =
                        Evidence.Acquisition
                            Evidence.WebDownload
                            (UTCTime (fromGregorian 2027 1 1) 0)
                            (User "owner")
                            Nothing
                    , Evidence.eiKind = Evidence.Invoice
                    , Evidence.eiNote = Nothing
                    }


-- | 投影を組み立て、記帳したすべての明細の未消込を問い合わせる。
openItems :: LedgerState -> [(TxHeader, [DomainEvent])] -> Int
openItems ledger txs =
    length
        ( show
            [ OpenItems.findOpenItemView (fromGregorian 2027 12 31) l projection
            | e <- findPostedEntries ledger
            , l <- lineIds e
            ]
        )
    where
        projection = foldl' OpenItems.applyEvent emptyOpenItemProjection (concatMap snd txs)


-- | 50 件ずつの組を 20 回採用した状態（版は合わせて 2000）。
adoptedTwenty :: LegalRuleState
adoptedTwenty =
    foldl'
        applyEvent
        emptyLegalRuleState
        [ RuleSetAdopted (rulesIn (T.pack ("set-" <> show k)) [k * 50 + 1 .. k * 50 + 50])
        | k <- [0 .. 19 :: Int]
        ]


uuidOf :: Int -> UUID
uuidOf i = fromWords 0 0 0 (fromIntegral i)


-- | 規則 @n@ 件それぞれに 2 つの版がある組（架空のデータ）。
rules :: Int -> RuleSet
rules n = rulesIn "bench" [1 .. n]


-- | 番号 @is@ の規則それぞれに 2 つの版がある、版 @v@ の組。
rulesIn :: T.Text -> [Int] -> RuleSet
rulesIn setVersion is =
    either (error . show) id $
        mkRuleSet (fromMaybe (error "set version") (mkRuleSetVersion setVersion)) $
            concat
                [ [ rule i 1 (fromGregorian 2026 10 1) (Just (fromGregorian 2027 9 30))
                  , rule i 2 (fromGregorian 2027 10 1) Nothing
                  ]
                | i <- is
                ]
    where
        rule i v from until' =
            LegalRule
                { ruleId = ruleIdOf i
                , ruleVersion = fromMaybe (error "version") (mkRuleVersion v)
                , appliesTo = anyone
                , effective = EffectivePeriod (fromGregorian 2026 4 1) from until'
                , preconditions = []
                , value = Percentage 0.2
                , exceptions = []
                , evaluator = EvaluatorVersion 1
                , source =
                    Source
                        "国税庁"
                        "bench"
                        "https://www.nta.go.jp/bench"
                        (fromGregorian 2025 4 1)
                        "1"
                        (Just (fromGregorian 2026 12 1))
                , review = PrimarySourceChecked
                }


ruleIdOf :: Int -> RuleId
ruleIdOf i = fromMaybe (error "rule id") (mkRuleId (T.pack ("bench.rule-" <> show i)))


main :: IO ()
main = do
    rich <- richHistory
    closing <- closingHistory
    many <- transactions 300
    let
        txsOf h = [(header, toList events) | (header, events) <- historyTxs h]
        encoded h = map (uncurry encodeTx) (txsOf h)
        latest = AtTime (UTCTime (fromGregorian 2100 1 1) 0)
        ledgerOf = bookLedger . historyState
        evidenceSizes = [100, 400]
    defaultMain
        [ bgroup
            "application"
            [ bench "rich history (every use case)" (whnfIO (deepForce . historyState <$> richHistory))
            , bench "closing history (12 months)" (whnfIO (deepForce . historyState <$> closingHistory))
            , bench "record 100 transactions" (whnfIO (deepForce . historyState <$> transactions 100))
            , bench "record 300 transactions" (whnfIO (deepForce . historyState <$> transactions 300))
            ]
        , bgroup
            "replay"
            [ bench "rich" (whnf (either (const ()) deepForce . asRecordedAt latest) (txsOf rich))
            , bench "300 transactions" (whnf (either (const ()) deepForce . asRecordedAt latest) (txsOf many))
            ]
        , bgroup
            "codec"
            [ bench "encode rich" (whnf (sum . map LBS.length . encoded) rich)
            , bench
                "decode rich"
                (whnf (length . mapMaybe (either (const Nothing) Just . decodeTx)) (encoded rich))
            , bench "encode 300 transactions" (whnf (sum . map LBS.length . encoded) many)
            , bench
                "decode 300 transactions"
                (whnf (length . mapMaybe (either (const Nothing) Just . decodeTx)) (encoded many))
            ]
        , bgroup
            "query"
            [ bench "journal view (300 transactions)" (whnf (length . show . journalView) (ledgerOf many))
            , bench "open items (300 transactions)" (whnf (openItems (ledgerOf many)) (txsOf many))
            , bench
                "knowledge at (rich)"
                (whnf (length . show . knowledgeAt (fromGregorian 2027 12 31)) (historyState rich))
            , bench "lineage (closing)" (whnf (either (const ()) deepForce . linearize . map fst) (txsOf closing))
            ]
        , bgroup
            "evidence"
            [bench ("acquire " <> show n) (whnf (deepForce . acquired) n) | n <- evidenceSizes]
        , bgroup
            "legal rule"
            [ bench
                "select from 1000 rules"
                ( whnf
                    ( \set ->
                        deepForce
                            [ selectRule set (ruleIdOf i) (Subject Nothing Nothing Nothing) (fromGregorian 2027 10 1)
                            | i <- [1 .. 1000]
                            ]
                    )
                    (rules 500)
                )
            , bench
                "adopt 500 known rules onto 20 sets"
                ( whnf
                    (either (const ()) deepForce . decide (AdoptRuleSet (rulesIn "again" [1 .. 500])))
                    adoptedTwenty
                )
            , bench
                "check a set of 1000 rules"
                ( whnf
                    ( either (const ()) deepForce
                        . mkRuleSet (fromMaybe (error "v") (mkRuleSetVersion "b"))
                        . ruleSetRules
                    )
                    (rules 500)
                )
            ]
        , bgroup
            "ipc"
            [ bench "encode announce" (whnf (BS.length . encodeToEngine) (Announce 42 (BS.replicate 32 7)))
            , bench
                "parse and render IPv6"
                (whnf (fmap (T.length . renderAddress) . parseAddress) "[2001:db8:0:0:1:0:0:1]:4433")
            ]
        , bgroup
            "presenter"
            [ bench
                "rule basis (1000 rules, both languages)"
                ( whnf
                    ( \set ->
                        length
                            (show [presentRuleBasis lang (ruleRef r) | lang <- [English, Japanese], r <- ruleSetRules set])
                    )
                    (rules 500)
                )
            , bench
                "journal screen (300 transactions)"
                (whnf (length . show . presentJournal Japanese (Just "bench")) (ledgerOf many))
            ]
        ]
