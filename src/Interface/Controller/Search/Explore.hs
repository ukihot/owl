{- | 探索検索（@owl explore@、要件定義 8.31）：帳簿を開き、射影を作って探索検索に渡し、候補を正本と照合して示す。
探索検索の部品は起動の組み立て（@app/Main.hs@）が関数として渡す。画面はその部品と IPC を知らない（FR-SRH-002）。
-}
module Interface.Controller.Search.Explore
    ( Asker
    , Explorer
    , Indexer
    , ExploreKey (..)
    , runExplore
    )
where

import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.UUID.Types (UUID)

import Domain.Shared.Actor (declaredUser)
import Infrastructure.OpenBook
import Interface.Catalog.Language (Language)
import Interface.Catalog.Search.Explore (noBookText)
import Interface.Catalog.Token (defaultActorName)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Presenter.Search.Explore
import Query.ExploratorySearch


-- | クエリから候補（識別子とスコア、探索検索が並べた順）を得る。
type Asker = ExploreQuery -> IO (Either ExploreUnavailable [(Text, Float)])


-- | 射影の索引を一度だけ作り、クエリの候補を得る（@owl explore@）。
type Explorer = [SearchDocument] -> Asker


{- | 射影の索引を作り（索引に加えた件数を知らせる）、準備ができたら問い合わせの口を渡す（画面、FR-SRH-013）。
口は渡した関数が返るまで使え、返ると索引を消す。
-}
type Indexer =
    [SearchDocument] -> (Int -> IO ()) -> (Asker -> IO ()) -> IO (Either ExploreUnavailable ())


-- | 探索検索の画面の操作（既定のキーと説明は 'Interface.Catalog.Keys'）。
data ExploreKey
    = RunSearch
    | CloseExplore
    deriving stock (Bounded, Enum, Eq, Ord, Show)


runExplore :: Language -> KeyStore -> UUID -> FilePath -> Text -> Int -> Explorer -> IO Outcome
runExplore lang keys peer root text limit explore = case mkExploreQuery text limit of
    Left err -> pure (Outcome (Notice Failed [presentQueryError lang err]) 2)
    Right query ->
        openBook keys peer (declaredUser defaultActorName) root >>= \case
            Left err -> pure (Outcome (presentFailure lang plainLabels (NotSaved err)) 4)
            Right b
                | isNothing (openedRepository b) -> pure (Outcome (Notice Failed [noBookText lang]) 4)
                | otherwise -> do
                    let
                        state = openedState b
                        documents = projectDocuments state
                    explore documents query >>= \case
                        Left why -> pure (Outcome (Notice Failed (presentUnavailable lang why)) 4)
                        Right candidates ->
                            pure
                                ( Outcome
                                    (Notice Succeeded (presentExplore lang RebuiltNow state (matchCandidates documents candidates)))
                                    0
                                )
