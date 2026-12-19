{- | 分岐した系列の統合と競合の解決（設計書 9.3.3・9.11.7）。

統合 Tx は親の集合と統合規則の版だけから決定論的に導く。どの端末が統合しても
同じ ID・同じ内容になり、重複として一つにまとまる（FR-DST-010）。
競合がある分岐は自動で統合せず、利用者が残す系列を選んで解決 Tx を作る。
除外した Tx は正本に残り、イベントだけが適用されない。

純粋な関数で、保存は Infrastructure が行う。
-}
module Application.Command.Merge
    ( MergeError (..)
    , Merged (..)
    , ConflictKind (..)
    , ConflictReport (..)
    , TrialBalanceDifference (..)
    , mergeRule
    , mergeTxId
    , mergeBranches
    , mergeBranchesWithDigests
    , conflictReport
    , resolveBranches
    , newErrors
    )
where

import Control.Monad (unless)
import Data.Bits ((.&.), (.|.))
import Data.Foldable (toList)
import Data.List (sort, sortOn)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.UUID.Types (UUID)
import Data.Word (Word8)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Application.Command.Env (CommandEnv (..), txIdOf)
import Domain.Book
import Domain.Book.Account (AccountId, code, findAccount, name)
import Domain.Event (DomainEvent, isBookWide, touchedRecords)
import Domain.Ledger.Journal (findPostedEntries, journalLines, lineAccount, signedAmount)
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Check
    ( CheckResult
    , CheckStatus (Error)
    , checkFindings
    , checkId
    , checkStatus
    , mkCheckResult
    )
import Domain.Shared.Digest (TxDigest, digestHex, sha256Text)
import Domain.Shared.Id (Id (..), Kind (KTx))


data MergeError
    = MergeLineage [LineageError]
    | NothingToMerge
    | UnknownLocalTip (Id 'KTx)
    | -- | MG1：両方の系列が言及した記録
      SameRecords (NonEmpty UUID)
    | -- | MG2：帳簿全体に効く記録を含む、一方の系列だけの Tx
      BookWideChange (NonEmpty (Id 'KTx))
    | -- | MG3：統合した帳簿で新しく生じた Error
      MergedBookInvalid [CheckResult]
    | MergeReplayFailed TransactionError
    | EmptyResolveReason
    | -- | 承認必須の方針で、承認なしに解決しようとした（6.25.5）
      ResolveApprovalRequired
    deriving stock (Eq, Show)


-- | 追記する統合 Tx（または解決 Tx）と、その後の状態。
data Merged = Merged {
    mergedTx :: TxHeader
    , mergedState :: BookState
    }
    deriving stock (Eq, Show)


data ConflictKind
    = ConflictSameRecords (NonEmpty UUID)
    | ConflictBookWide (NonEmpty (Id 'KTx))
    | ConflictInvalid [CheckResult]
    deriving stock (Eq, Show)


-- | 系列ごとに残高が違う科目（試算表の差、FR-DST-008）。残高は借方を正とする。
data TrialBalanceDifference = TrialBalanceDifference {
    diffAccount :: AccountId
    , diffAccountCode :: Text
    , diffAccountName :: Text
    , diffBalances :: [(Id 'KTx, Integer)]
    -- ^ 系列の末端ごとの残高（その系列に科目や転記がなければ零）。
    }
    deriving stock (Eq, Show)


-- | 競合の確認（FR-DST-008）。末端・競合の種類・系列ごとの Tx・試算表の差。
data ConflictReport = ConflictReport {
    conflictTips :: NonEmpty (Id 'KTx)
    , conflictKinds :: [ConflictKind]
    , conflictBranches :: [(Id 'KTx, [Id 'KTx])]
    , conflictTrialBalance :: [TrialBalanceDifference]
    }
    deriving stock (Eq, Show)


mergeRule :: Text
mergeRule = "owl-merge/1"


{- | 統合 Tx の ID（9.3.3）：規則と、Tx ID 順に並べた親の (ID, TxDigest) の列から UUIDv8 を導く。
主体・端末・署名・到着時刻は混ぜない。
-}
mergeTxId :: [(Id 'KTx, TxDigest)] -> Id 'KTx
mergeTxId parents = Id (uuidV8 bytes)
    where
        material =
            T.intercalate
                "\n"
                ( "owl/merge-id/1"
                    : mergeRule
                    : [UUID.toText u <> " " <> digestHex d | (Id u, d) <- sortOn fst parents]
                )
        bytes = hexBytes (digestHex (sha256Text material))
        hexBytes = BS.pack . pairs . T.unpack
        pairs (a : b : rest) = (nibble a * 16 + nibble b) : pairs rest
        pairs _ = []
        nibble c
            | '0' <= c && c <= '9' = fromIntegral (fromEnum c - fromEnum '0')
            | 'a' <= c && c <= 'f' = fromIntegral (fromEnum c - fromEnum 'a' + 10)
            | otherwise = 0 :: Word8
        uuidV8 bs = case BS.unpack (BS.take 16 bs) of
            [a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p] ->
                UUID.fromWords
                    (word a b c d)
                    (word e f ((g .&. 0x0f) .|. 0x80) h)
                    (word ((i .&. 0x3f) .|. 0x80) j k l)
                    (word m n o p)
            _ -> UUID.nil
        word a b c d =
            fromIntegral a * 16777216 + fromIntegral b * 65536 + fromIntegral c * 256 + fromIntegral d


type History = [(TxHeader, [DomainEvent])]


-- | 親の TxDigest が分からない文脈（純粋な判断だけ）での統合。ID は親の ID だけから導く。
mergeBranches :: CommandEnv -> Id 'KTx -> History -> Either MergeError Merged
mergeBranches _ local txs = mergeBranchesWithDigests local Map.empty txs


{- | 競合（MG1〜MG3）がない分岐を統合する。親は Tx ID 順、先頭の親の系列を土台に、
残りを親子関係を満たす順（同順位は Tx ID 順）に並べる（9.3.3）。
@local@ は統合を実行する端末の末端で、内容には影響しない。
-}
mergeBranchesWithDigests
    :: Id 'KTx -> Map (Id 'KTx) TxDigest -> History -> Either MergeError Merged
mergeBranchesWithDigests local digests txs = do
    (lineage, tips) <- diverged local txs
    let
        parents = sort (toList tips)
        base = firstOr local parents
        baseAncestors = ancestorsOf txs base
        order =
            topoOrder
                txs
                (Set.fromList (concatMap (toList . ancestorsOf txs) parents) `Set.difference` baseAncestors)
        (mine, theirs) = branchSplit txs base tips
    checkConflicts txs mine theirs
    book <- bookOf txs base
    let
        parentDigests =
            [(p, Map.findWithDefault (sha256Text (UUID.toText (unId p))) p digests) | p <- parents]
        header =
            TxHeader {
                txBook = book
                , txId = mergeTxId parentDigests
                , txLink = Merges (nonEmpty' parents) order
                , txActor = System mergeRule
                , txRecordedAt = UTCTime (fromGregorian 1970 1 1) 0
                }
    state <- replayAll (orderedHistory txs lineage <> [(header, [])])
    checkMerged txs tips state
    pure (Merged header state)
    where
        unId (Id u) = u
        nonEmpty' = \case
            x : xs -> x :| xs
            [] -> local :| []


-- | 競合の内容を確認する（FR-DST-008）。分岐していなければ 'NothingToMerge'。
conflictReport :: History -> Either MergeError ConflictReport
conflictReport txs = do
    lineage <- first' MergeLineage (linearize (map fst txs))
    unless (isDiverged lineage) (Left NothingToMerge)
    let
        tips = lineageTips lineage
        base = firstOr (case tips of x :| _ -> x) (sort (toList tips))
        (mine, theirs) = branchSplit txs base tips
        kinds =
            [ConflictSameRecords xs | Just xs <- [nonEmpty (Set.toAscList (sharedRecords mine theirs))]]
                <> [ConflictBookWide xs | Just xs <- [nonEmpty (bookWideTxs mine theirs)]]
                <> case mergedInvalid txs tips of
                    [] -> []
                    errors -> [ConflictInvalid errors]
    pure
        ConflictReport {
            conflictTips = tips
            , conflictKinds = kinds
            , conflictBranches =
                [(tip, sort (toList (branchOnly txs tip tips))) | tip <- toList tips]
            , conflictTrialBalance = trialBalanceDifferences txs tips
            }
    where
        first' f = either (Left . f) Right


{- | 競合のある分岐を、残す系列（@keep@）を選んで解決する（9.11.7）。
除外する系列の Tx は正本に残り、理由とともに解決 Tx に記録する。
-}
resolveBranches :: CommandEnv -> Id 'KTx -> Text -> History -> Either MergeError Merged
resolveBranches env keep reason txs
    | T.null (T.strip reason) = Left EmptyResolveReason
    | otherwise = do
        (lineage, tips) <- diverged keep txs
        book <- bookOf txs keep
        let
            parents = sort (toList tips)
            kept = ancestorsOf txs keep
            excludedSet =
                Set.fromList (concatMap (toList . ancestorsOf txs) parents) `Set.difference` kept
            excluded = topoOrder txs excludedSet
            base = firstOr keep parents
            order =
                topoOrder
                    txs
                    (kept `Set.difference` ancestorsOf txs base `Set.difference` excludedSet)
            header =
                TxHeader {
                    txBook = book
                    , txId = txIdOf env
                    , txLink = Resolves (keepParents parents keep) order excluded (T.strip reason)
                    , txActor = envActor env
                    , txRecordedAt = envRecordedAt env
                    }
        state <- replayAll (orderedHistory txs lineage <> [(header, [])])
        pure (Merged header state)
    where
        -- 先頭の親は残す系列の末端にし、再生の土台を残す系列に置く
        keepParents parents keptTip = keptTip :| filter (/= keptTip) parents


diverged :: Id 'KTx -> History -> Either MergeError (Lineage, NonEmpty (Id 'KTx))
diverged local txs = do
    lineage <- either (Left . MergeLineage) Right (linearize (map fst txs))
    unless (isDiverged lineage) (Left NothingToMerge)
    unless (local `elem` lineageTips lineage) (Left (UnknownLocalTip local))
    pure (lineage, lineageTips lineage)


bookOf :: History -> Id 'KTx -> Either MergeError BookId
bookOf txs tip =
    maybe (Left (UnknownLocalTip tip)) (Right . txBook . fst) (Map.lookup tip (byId txs))


byId :: History -> Map (Id 'KTx) (TxHeader, [DomainEvent])
byId txs = Map.fromList [(txId h, (h, es)) | (h, es) <- txs]


ancestorsOf :: History -> Id 'KTx -> Set (Id 'KTx)
ancestorsOf txs = go Set.empty . (: [])
    where
        table = byId txs
        go seen = \case
            [] -> seen
            x : rest
                | x `Set.member` seen -> go seen rest
                | otherwise ->
                    go
                        (Set.insert x seen)
                        (maybe [] (txParents . txLink . fst) (Map.lookup x table) <> rest)


-- | その末端の系列だけにある Tx（他の末端の系列と共通でないもの）。
branchOnly :: History -> Id 'KTx -> NonEmpty (Id 'KTx) -> Set (Id 'KTx)
branchOnly txs tip tips =
    ancestorsOf txs tip
        `Set.difference` Set.fromList
            (concatMap (toList . ancestorsOf txs) (filter (/= tip) (toList tips)))


-- | 土台の系列だけの Tx と、それ以外の系列だけの Tx（MG1・MG2 の判定用）。
branchSplit :: History -> Id 'KTx -> NonEmpty (Id 'KTx) -> (History, History)
branchSplit txs base tips = (pick mine, pick theirs)
    where
        mine = branchOnly txs base tips
        theirs =
            Set.fromList
                (concatMap (toList . ancestorsOf txs) (filter (/= base) (toList tips)))
                `Set.difference` ancestorsOf txs base
        pick ids = [(h, es) | (h, es) <- txs, txId h `Set.member` ids]


sharedRecords :: History -> History -> Set UUID
sharedRecords mine theirs = touched mine `Set.intersection` touched theirs
    where
        touched = foldMap (foldMap touchedRecords . snd)


bookWideTxs :: History -> History -> [Id 'KTx]
bookWideTxs mine theirs =
    [txId h | (h, events) <- mine <> theirs, any isBookWide events]


checkConflicts :: History -> History -> History -> Either MergeError ()
checkConflicts _ mine theirs = do
    mapM_ (Left . SameRecords) (nonEmpty (Set.toAscList (sharedRecords mine theirs)))
    mapM_ (Left . BookWideChange) (nonEmpty (bookWideTxs mine theirs))


{- | 系列ごとの試算表（転記済み仕訳の科目別残高）を比べ、残高が違う科目だけを出す。
系列を再生できない場合は差を出さない（競合の種類で別に示す）。
-}
trialBalanceDifferences :: History -> NonEmpty (Id 'KTx) -> [TrialBalanceDifference]
trialBalanceDifferences txs tips = case traverse branchState (toList tips) of
    Left _ -> []
    Right states ->
        [ TrialBalanceDifference account (codeOf account) (nameOf account) balances
        | account <- Set.toAscList accounts
        , let
            balances =
                [(tip, Map.findWithDefault 0 account (balancesOf state)) | (tip, state) <- zip (toList tips) states]
        , length (Set.fromList (map snd balances)) > 1
        ]
        where
            accounts = foldMap (Map.keysSet . balancesOf) states
            balancesOf state =
                Map.fromListWith
                    (+)
                    [ (lineAccount line, signedAmount line)
                    | entry <- findPostedEntries (bookLedger state)
                    , line <- journalLines entry
                    ]
            accountOf account = foldr (\state found -> maybe found Just (findAccount account (bookChart state))) Nothing states
            codeOf account = maybe (UUID.toText (unId account)) code (accountOf account)
            nameOf account = maybe "" name (accountOf account)
            unId (Id u) = u
    where
        branchState tip =
            replayAll [(h, es) | (h, es) <- txs, txId h `Set.member` ancestorsOf txs tip]


-- | 統合後の帳簿で新しく生じた Error（MG3）。競合報告と統合の両方で使う。
mergedInvalid :: History -> NonEmpty (Id 'KTx) -> [CheckResult]
mergedInvalid txs tips = case (traverse branchState (toList tips), replayAll txs) of
    (Right states, Right merged) -> newErrors states merged
    _ -> []
    where
        branchState tip =
            replayAll [(h, es) | (h, es) <- txs, txId h `Set.member` ancestorsOf txs tip]


checkMerged :: History -> NonEmpty (Id 'KTx) -> BookState -> Either MergeError ()
checkMerged txs tips merged = do
    states <- traverse branchState (toList tips)
    case newErrors states merged of
        [] -> Right ()
        errors -> Left (MergedBookInvalid errors)
    where
        branchState tip =
            replayAll [(h, es) | (h, es) <- txs, txId h `Set.member` ancestorsOf txs tip]


orderedHistory :: History -> Lineage -> History
orderedHistory txs lineage =
    [(h, Map.findWithDefault [] (txId h) eventsOf) | h <- lineageOrder lineage]
    where
        eventsOf = Map.map snd (byId txs)


replayAll :: History -> Either MergeError BookState
replayAll txs = case linearize (map fst txs) of
    Right lineage -> either (Left . MergeReplayFailed) Right (replayHistory (orderedHistory txs lineage))
    Left _ -> either (Left . MergeReplayFailed) Right (replayHistory txs)


-- | 親がすべて先に並ぶ順（同順位は Tx ID 順）。
topoOrder :: History -> Set (Id 'KTx) -> [Id 'KTx]
topoOrder txs = go Set.empty . Set.toAscList
    where
        table = byId txs
        parentsOf i = maybe [] (txParents . txLink . fst) (Map.lookup i table)
        go _ [] = []
        go placed remaining =
            case filter ready remaining of
                [] -> remaining
                next : _ -> next : go (Set.insert next placed) (filter (/= next) remaining)
            where
                ready i = all (\p -> p `Set.member` placed || p `Set.notMember` Set.fromList remaining) (parentsOf i)


-- | 統合した帳簿の Error の指摘のうち、どの系列の帳簿にもなかったもの（MG3）。
newErrors :: [BookState] -> BookState -> [CheckResult]
newErrors before merged =
    [ mkCheckResult (checkId result) Error fresh
    | result <- checkBook emptyCheckInputs merged
    , checkStatus result == Error
    , let
        known =
            [ f
            | state <- before
            , r <- checkBook emptyCheckInputs state
            , checkId r == checkId result
            , f <- checkFindings r
            ]
        fresh = filter (`notElem` known) (checkFindings result)
    , not (null fresh)
    ]


firstOr :: a -> [a] -> a
firstOr fallback = \case
    x : _ -> x
    [] -> fallback
