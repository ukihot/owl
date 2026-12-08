{- | 事業所（Master、設計書 6.23.1）。

'Office' と 'OfficeState' の構成子は公開しない。事業所の状態を変えられるのは
'decide' が検証して返した 'OfficeEvent' を 'applyEvent' することだけである。
-}
module Owl.Domain.Office
    ( OfficeId
    , OfficeAddress (..)
    , OfficeInput (..)
    , Office
    , officeId
    , officeContent
    , closedOn
    , isPrimary
    , isOpen
    , OfficeState
    , emptyOffices
    , findOffice
    , findAllOffices
    , findPrimaryOffice
    , OfficeCommand (..)
    , OfficeEvent (..)
    , OfficeError (..)
    , PrimaryProblem (..)
    , OfficeIssue (..)
    , decide
    , applyEvent
    , validateOffices
    )
where

import Data.Data (Data)
import Data.Foldable (find)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Reason (Reason)
import Owl.Domain.Shared.Validation (Validation, check, toEither)


type OfficeId = Id 'KOffice


data OfficeAddress = OfficeAddress {postalCode :: Maybe Text, addressLines :: NonEmpty Text}
    deriving stock (Data, Eq, Generic, Show)


-- | 利用者が入力する事業所の内容。
data OfficeInput = OfficeInput {officeName :: Text, officeAddress :: OfficeAddress, openedOn :: Day}
    deriving stock (Data, Eq, Generic, Show)


data Office = Office
    { officeId :: OfficeId
    , officeContent :: OfficeInput
    , closedOn :: Maybe Day
    , isPrimary :: Bool
    }
    deriving stock (Data, Eq, Generic, Show)


newtype OfficeState = OfficeState (Map OfficeId Office)
    deriving stock (Data, Eq, Generic, Show)


data OfficeCommand
    = RegisterOffice OfficeId OfficeInput
    | ChangeOffice OfficeId OfficeInput Reason
    | SetPrimaryOffice OfficeId Reason
    | -- | 閉鎖日と、閉鎖するのが主たる事業所のときの後継。
      CloseOffice OfficeId Day (Maybe OfficeId) Reason
    deriving stock (Data, Eq, Generic, Show)


data OfficeEvent
    = -- | 登録した事業所と、主たる事業所として登録したか。
      OfficeRegistered OfficeId OfficeInput Bool
    | OfficeChanged OfficeId OfficeInput Reason
    | -- | 旧事業所の解除と新事業所の指定。
      PrimaryOfficeChanged OfficeId OfficeId Reason
    | OfficeClosed OfficeId Day Reason
    deriving stock (Data, Eq, Generic, Show)


data PrimaryProblem
    = AlreadyPrimary
    | ClosedOfficeAsPrimary
    | SuccessorRequired
    | SuccessorNotNeeded
    | SuccessorIsSelf
    | -- | 読み込んだ状態に主たる事業所がない（CHK-MST-01 の不整合）。
      NoCurrentPrimary
    deriving stock (Data, Eq, Generic, Show)


data OfficeError
    = DuplicateOfficeId OfficeId
    | OfficeNotFound OfficeId
    | BlankOfficeName
    | BlankAddressLine
    | InvalidOfficeDates
    | OfficeAlreadyClosed OfficeId
    | InvalidPrimaryOffice PrimaryProblem
    deriving stock (Data, Eq, Generic, Show)


-- | 読み込んだ状態の不整合（CHK-MST-01）。
data OfficeIssue
    = NoPrimaryOffice
    | ManyPrimaryOffices [OfficeId]
    | ClosedPrimaryOffice OfficeId
    | OfficeDatesInverted OfficeId
    deriving stock (Data, Eq, Generic, Show)


isOpen :: Office -> Bool
isOpen = null . closedOn


emptyOffices :: OfficeState
emptyOffices = OfficeState Map.empty


findOffice :: OfficeId -> OfficeState -> Maybe Office
findOffice i (OfficeState m) = Map.lookup i m


findAllOffices :: OfficeState -> [Office]
findAllOffices (OfficeState m) = Map.elems m


hasOffices :: OfficeState -> Bool
hasOffices (OfficeState m) = not (Map.null m)


-- | 開設中の主たる事業所（MS1 が成り立つ状態ではちょうど一つ）。
findPrimaryOffice :: OfficeState -> Maybe Office
findPrimaryOffice = find (\o -> isPrimary o && isOpen o) . findAllOffices


-- | 入力の自己検証：名称と住所の各行は空でない。
validateInput :: OfficeInput -> Validation [OfficeError] ()
validateInput i =
    check (not (blank (officeName i))) BlankOfficeName
        *> check (not (any blank (addressLines (officeAddress i)))) BlankAddressLine
    where
        blank = T.null . T.strip


-- | MS2：閉鎖日は開設日以前にならない。
datesConsistent :: Day -> Maybe Day -> Bool
datesConsistent opened = maybe True (opened <=)


-- | 主たる事業所に指定できるか（MS1, MS2）。
validatePrimaryCandidate :: Office -> Validation [OfficeError] ()
validatePrimaryCandidate o = check (isOpen o) (InvalidPrimaryOffice ClosedOfficeAsPrimary)


-- | 閉鎖できるか（MS2）。
validateClosing :: Day -> Office -> Validation [OfficeError] ()
validateClosing day o =
    check (isOpen o) (OfficeAlreadyClosed (officeId o))
        *> check (datesConsistent (openedOn (officeContent o)) (Just day)) InvalidOfficeDates


{- | 事業所群をまたぐ主たる事業所の一意性（MS1）はここで判断する。
主たる事業所の切替と閉鎖は、旧事業所の解除と新事業所の指定を一つの判断で返す。
-}
decide :: OfficeCommand -> OfficeState -> Either [OfficeError] [OfficeEvent]
decide command state = case command of
    RegisterOffice i content ->
        toEither $
            [OfficeRegistered i content (not (hasOffices state))]
                <$ ( check (isNothing (findOffice i state)) (DuplicateOfficeId i)
                        *> validateInput content
                   )
    ChangeOffice i content r -> withOffice i \o ->
        toEither $
            [OfficeChanged i content r]
                <$ ( validateInput content
                        *> check (datesConsistent (openedOn content) (closedOn o)) InvalidOfficeDates
                   )
    SetPrimaryOffice i r -> withOffice i \o -> case findPrimaryOffice state of
        Just current
            | officeId current == i -> Left [InvalidPrimaryOffice AlreadyPrimary]
            | otherwise ->
                toEither ([PrimaryOfficeChanged (officeId current) i r] <$ validatePrimaryCandidate o)
        Nothing -> Left [InvalidPrimaryOffice NoCurrentPrimary]
    CloseOffice i day successor r -> withOffice i \o -> do
        switch <- case (isPrimary o, successor) of
            (True, Nothing) -> Left [InvalidPrimaryOffice SuccessorRequired]
            (False, Just _) -> Left [InvalidPrimaryOffice SuccessorNotNeeded]
            (False, Nothing) -> Right []
            (True, Just s)
                | s == i -> Left [InvalidPrimaryOffice SuccessorIsSelf]
                | otherwise -> withOffice s \next ->
                    toEither ([PrimaryOfficeChanged i s r] <$ validatePrimaryCandidate next)
        toEither ((switch <> [OfficeClosed i day r]) <$ validateClosing day o)
    where
        withOffice i k = maybe (Left [OfficeNotFound i]) k (findOffice i state)


-- | 検証済みのイベントを反映する。検証はしない（設計書 4.3 規則1）。
applyEvent :: OfficeState -> OfficeEvent -> OfficeState
applyEvent (OfficeState m) = \case
    OfficeRegistered i content primary -> OfficeState (Map.insert i (Office i content Nothing primary) m)
    OfficeChanged i content _ -> OfficeState (Map.adjust (\o -> o {officeContent = content}) i m)
    PrimaryOfficeChanged old new _ ->
        OfficeState
            (Map.adjust (\o -> o {isPrimary = True}) new (Map.adjust (\o -> o {isPrimary = False}) old m))
    OfficeClosed i day _ -> OfficeState (Map.adjust (\o -> o {closedOn = Just day}) i m)


-- | 読み込んだ状態の整合（CHK-MST-01）。正しい 'decide' の結果だけからは生じないが、受信・復元したデータを検査する。
validateOffices :: OfficeState -> [OfficeIssue]
validateOffices state =
    [NoPrimaryOffice | null openPrimaries]
        <> [ManyPrimaryOffices (map officeId openPrimaries) | length openPrimaries > 1]
        <> [ClosedPrimaryOffice (officeId o) | o <- offices, isPrimary o, not (isOpen o)]
        <> [ OfficeDatesInverted (officeId o)
           | o <- offices
           , not (datesConsistent (openedOn (officeContent o)) (closedOn o))
           ]
    where
        offices = findAllOffices state
        openPrimaries = filter (\o -> isPrimary o && isOpen o) offices
