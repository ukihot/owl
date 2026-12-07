{-# LANGUAGE OrPatterns #-}

{- | 証憑（設計書 6.3, FR-EVD-*）。

集約は 3 つ：証憑そのもの（'Evidence'）、記録との関連付け（'EvidenceLink'）、証憑不要・取得不能の宣言（'EvidenceWaiver'）。
どれも消さず、状態の変化（置換・取下げ・関連付けの解除・宣言の取消）を理由とともに残す。
関連付けの対象が存在するかは他の集約を読む必要があるため、文脈から受け取る関数で判断する。
-}
module Owl.Domain.Evidence
    ( EvidenceId
    , LinkId
    , ContentHash
    , mkContentHash
    , hashContent
    , EvidenceKind (..)
    , EvidenceInput (..)
    , EvidenceStatus (..)
    , Evidence
    , evidenceId
    , contentHash
    , size
    , mediaType
    , originalName
    , evidenceKind
    , issuedOn
    , issuer
    , evidenceNote
    , evidenceStatus
    , LinkStatus (..)
    , EvidenceLink
    , linkId
    , linkSubject
    , linkedEvidence
    , linkStatus
    , linkNote
    , WaiverKind (..)
    , WaiverStatus (..)
    , EvidenceWaiver
    , waiverId
    , waiverSubject
    , waiverKind
    , waiverReason
    , waiverStatus
    , SubjectEvidenceStatus (..)
    , EvidenceState
    , emptyEvidenceState
    , findEvidence
    , findAllEvidence
    , findEvidenceByHash
    , findLink
    , findAllLinks
    , findWaiver
    , findAllWaivers
    , findLinksOf
    , deriveSubjectEvidenceStatus
    , deriveEvidenceRequirementStatus
    , FileStatus (..)
    , checkEvidence
    , activeEvidenceReferences
    , EvidenceContext (..)
    , EvidenceCommand (..)
    , EvidenceEvent (..)
    , EvidenceError (..)
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Foldable (traverse_)
import Data.List (find, nub)
import Data.Map.Strict (Map)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Owl.Domain.Shared.Check (CheckResult)
import Owl.Domain.Shared.ContentHash (ContentHash, hashContent, parseContentHash)
import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Reason
import Owl.Domain.Shared.Ref
import Owl.Domain.Shared.Validation

import Owl.Domain.Shared.Check qualified as Check


type EvidenceId = Id 'KEvidence


type LinkId = Id 'KLink


data EvidenceKind = Invoice | Receipt | Contract | BankStatement | CardStatement | OtherEvidence
    deriving stock (Data, Eq, Generic, Show)


data EvidenceInput = EvidenceInput
    { eiHash :: ContentHash
    , eiSize :: Integer
    , eiMediaType :: Text
    , eiOriginalName :: Text
    , eiKind :: EvidenceKind
    , eiIssuedOn :: Maybe Day
    , eiIssuer :: Maybe Text
    , eiNote :: Maybe Text
    }
    deriving stock (Data, Eq, Generic, Show)


data EvidenceStatus = Current | Superseded EvidenceId Reason | Withdrawn Reason
    deriving stock (Data, Eq, Generic, Show)


data Evidence = Evidence
    { storedEvidenceId :: EvidenceId
    , registeredInput :: EvidenceInput
    , storedEvidenceStatus :: EvidenceStatus
    }
    deriving stock (Data, Eq, Generic, Show)


data LinkStatus = Linked | Unlinked Reason
    deriving stock (Data, Eq, Generic, Show)


data EvidenceLink = EvidenceLink
    { storedLinkId :: LinkId
    , storedLinkSubject :: EntityRef
    , storedLinkedEvidence :: EvidenceId
    , storedLinkStatus :: LinkStatus
    , storedLinkNote :: Maybe Text
    }
    deriving stock (Data, Eq, Generic, Show)


data WaiverKind = NotRequired | Unobtainable
    deriving stock (Data, Eq, Generic, Show)


data WaiverStatus = InEffect | Revoked Reason
    deriving stock (Data, Eq, Generic, Show)


data EvidenceWaiver = EvidenceWaiver
    { storedWaiverId :: LinkId
    , storedWaiverSubject :: EntityRef
    , storedWaiverKind :: WaiverKind
    , storedWaiverReason :: Reason
    , storedWaiverStatus :: WaiverStatus
    }
    deriving stock (Data, Eq, Generic, Show)


evidenceId :: Evidence -> EvidenceId
evidenceId = storedEvidenceId


contentHash :: Evidence -> ContentHash
contentHash = eiHash . registeredInput


size :: Evidence -> Integer
size = eiSize . registeredInput


mediaType :: Evidence -> Text
mediaType = eiMediaType . registeredInput


originalName :: Evidence -> Text
originalName = eiOriginalName . registeredInput


evidenceKind :: Evidence -> EvidenceKind
evidenceKind = eiKind . registeredInput


issuedOn :: Evidence -> Maybe Day
issuedOn = eiIssuedOn . registeredInput


issuer :: Evidence -> Maybe Text
issuer = eiIssuer . registeredInput


evidenceNote :: Evidence -> Maybe Text
evidenceNote = eiNote . registeredInput


evidenceStatus :: Evidence -> EvidenceStatus
evidenceStatus = storedEvidenceStatus


linkId :: EvidenceLink -> LinkId
linkId = storedLinkId


linkSubject :: EvidenceLink -> EntityRef
linkSubject = storedLinkSubject


linkedEvidence :: EvidenceLink -> EvidenceId
linkedEvidence = storedLinkedEvidence


linkStatus :: EvidenceLink -> LinkStatus
linkStatus = storedLinkStatus


linkNote :: EvidenceLink -> Maybe Text
linkNote = storedLinkNote


waiverId :: EvidenceWaiver -> LinkId
waiverId = storedWaiverId


waiverSubject :: EvidenceWaiver -> EntityRef
waiverSubject = storedWaiverSubject


waiverKind :: EvidenceWaiver -> WaiverKind
waiverKind = storedWaiverKind


waiverReason :: EvidenceWaiver -> Reason
waiverReason = storedWaiverReason


waiverStatus :: EvidenceWaiver -> WaiverStatus
waiverStatus = storedWaiverStatus


-- | ある記録の証憑の充足状態（FR-EVD-007）。未登録（NoEvidence）と、宣言済みの不要・取得不能を区別する。
data SubjectEvidenceStatus
    = Evidenced [EvidenceId]
    | Waived WaiverKind Reason
    | NoEvidence
    | EvidenceNotApplicable
    deriving stock (Data, Eq, Generic, Show)


data EvidenceState = EvidenceState
    { evidences :: Map EvidenceId Evidence
    , links :: Map LinkId EvidenceLink
    , waivers :: Map LinkId EvidenceWaiver
    }
    deriving stock (Data, Eq, Generic, Show)


newtype EvidenceContext = EvidenceContext {subjectExists :: EntityRef -> Bool}


data EvidenceCommand
    = RegisterEvidence EvidenceId EvidenceInput
    | -- | 旧証憑、新証憑、理由
      SupersedeEvidence EvidenceId EvidenceId Reason
    | WithdrawEvidence EvidenceId Reason
    | LinkEvidence LinkId EntityRef EvidenceId
    | LinkEvidenceWithNote LinkId EntityRef EvidenceId Text
    | UnlinkEvidence LinkId Reason
    | WaiveEvidence LinkId EntityRef WaiverKind Reason
    | RevokeWaiver LinkId Reason
    deriving stock (Data, Eq, Generic, Show)


data EvidenceEvent
    = EvidenceRegistered Evidence
    | EvidenceSuperseded EvidenceId EvidenceId Reason
    | EvidenceWithdrawn EvidenceId Reason
    | EvidenceLinked EvidenceLink
    | EvidenceUnlinked LinkId Reason
    | EvidenceWaived EvidenceWaiver
    | EvidenceWaiverRevoked LinkId Reason
    deriving stock (Data, Eq, Generic, Show)


data EvidenceError
    = InvalidContentHash Text
    | DuplicateEvidenceId EvidenceId
    | DuplicateEvidence EvidenceId
    | EmptyOriginalName
    | NegativeSize
    | EvidenceNotFound EvidenceId
    | NotCurrent EvidenceId
    | SameEvidence EvidenceId
    | DuplicateLinkId LinkId
    | SubjectNotFound EntityRef
    | InvalidSubject EntityRef
    | AlreadyLinked LinkId
    | LinkNotFound LinkId
    | AlreadyUnlinked LinkId
    | AlreadyWaived LinkId
    | SubjectAlreadyEvidenced EntityRef
    | WaiverNotFound LinkId
    | AlreadyRevoked LinkId
    deriving stock (Data, Eq, Generic, Show)


mkContentHash :: Text -> Either EvidenceError ContentHash
mkContentHash raw = maybe (Left (InvalidContentHash raw)) Right (parseContentHash raw)


emptyEvidenceState :: EvidenceState
emptyEvidenceState = EvidenceState Map.empty Map.empty Map.empty


findEvidence :: EvidenceId -> EvidenceState -> Maybe Evidence
findEvidence i = Map.lookup i . evidences


findAllEvidence :: EvidenceState -> [Evidence]
findAllEvidence = Map.elems . evidences


findEvidenceByHash :: ContentHash -> EvidenceState -> Maybe Evidence
findEvidenceByHash hash = find ((== hash) . contentHash) . Map.elems . evidences


findLink :: LinkId -> EvidenceState -> Maybe EvidenceLink
findLink i = Map.lookup i . links


-- | 解除された関連付けも含むすべての関連付け。
findAllLinks :: EvidenceState -> [EvidenceLink]
findAllLinks = Map.elems . links


findLinksOf :: EntityRef -> EvidenceState -> [EvidenceLink]
findLinksOf subject = filter isLinked . Map.elems . links
    where
        isLinked link = linkSubject link == subject && linkStatus link == Linked


findWaiver :: LinkId -> EvidenceState -> Maybe EvidenceWaiver
findWaiver i = Map.lookup i . waivers


-- | 撤回された宣言も含むすべての証憑不要・取得不能の宣言。
findAllWaivers :: EvidenceState -> [EvidenceWaiver]
findAllWaivers = Map.elems . waivers


findActiveWaiver :: EntityRef -> EvidenceState -> Maybe EvidenceWaiver
findActiveWaiver subject = find isActive . Map.elems . waivers
    where
        isActive waiver = waiverSubject waiver == subject && waiverStatus waiver == InEffect


activeEvidenceReferences :: EvidenceState -> [[EntityRef]]
activeEvidenceReferences state =
    [ [linkSubject link, RefEvidence (linkedEvidence link)]
    | link <- Map.elems (links state)
    , linkStatus link == Linked
    ]
        <> [[waiverSubject waiver] | waiver <- Map.elems (waivers state), waiverStatus waiver == InEffect]
        <> [ [RefEvidence (evidenceId e), RefEvidence related]
           | e <- Map.elems (evidences state)
           , Superseded related _ <- [evidenceStatus e]
           ]


deriveSubjectEvidenceStatus :: EntityRef -> EvidenceState -> SubjectEvidenceStatus
deriveSubjectEvidenceStatus subject state =
    case filter isCurrent (map linkedEvidence (findLinksOf subject state)) of
        [] -> maybe NoEvidence (\w -> Waived (waiverKind w) (waiverReason w)) (findActiveWaiver subject state)
        current -> Evidenced current
    where
        isCurrent i = (evidenceStatus <$> findEvidence i state) == Just Current


deriveEvidenceRequirementStatus :: Bool -> EntityRef -> EvidenceState -> SubjectEvidenceStatus
deriveEvidenceRequirementStatus required subject state = case deriveSubjectEvidenceStatus subject state of
    NoEvidence | not required -> EvidenceNotApplicable
    status -> status


data FileStatus = Intact | Missing | Altered ContentHash | Redacted | NotHashed
    deriving stock (Data, Eq, Generic, Show)


checkEvidence :: Map EvidenceId FileStatus -> [EntityRef] -> EvidenceState -> [CheckResult]
checkEvidence files required state =
    [ checkFiles "CHK-EVD-01" Check.Error (\case Altered _ -> True; _ -> False)
    , checkFiles "CHK-EVD-02" Check.Warning (== Missing)
    , if null required
        then Check.notApplicable "CHK-EVD-03"
        else
            Check.mkCheckResult
                "CHK-EVD-03"
                Check.Warning
                [ Check.Finding [subject]
                | subject <- nub required
                , deriveSubjectEvidenceStatus subject state == NoEvidence
                ]
    , case fileFindings (\status -> status == NotHashed || status == Redacted) of
        [] -> Check.notApplicable "CHK-EVD-04"
        findings -> Check.mkCheckResult "CHK-EVD-04" Check.NotChecked findings
    ]
    where
        fileFindings predicate =
            [ Check.Finding [RefEvidence i]
            | i <- Map.keys (evidences state)
            , predicate (Map.findWithDefault NotHashed i files)
            ]
        checkFiles i severity predicate
            | Map.null (evidences state) = Check.notApplicable i
            | otherwise = Check.mkCheckResult i severity (fileFindings predicate)


decide
    :: EvidenceContext -> EvidenceCommand -> EvidenceState -> Either [EvidenceError] [EvidenceEvent]
decide ctx command state = fmap (: []) . toEither $ case command of
    RegisterEvidence i input -> registerEvidence state i input
    SupersedeEvidence old new reason ->
        EvidenceSuperseded old new reason
            <$ (check (old /= new) (SameEvidence old) *> validateCurrent state old *> validateCurrent state new)
    WithdrawEvidence i reason -> EvidenceWithdrawn i reason <$ validateCurrent state i
    LinkEvidence i subject e -> linkEvidence ctx state i subject e Nothing
    LinkEvidenceWithNote i subject e note -> linkEvidence ctx state i subject e (Just note)
    UnlinkEvidence i reason -> unlinkEvidence state i reason
    WaiveEvidence i subject kind reason -> waiveEvidence ctx state i subject kind reason
    RevokeWaiver i reason -> revokeWaiver state i reason


registerEvidence
    :: EvidenceState -> EvidenceId -> EvidenceInput -> Validation [EvidenceError] EvidenceEvent
registerEvidence state i input =
    EvidenceRegistered (Evidence i input Current)
        <$ ( check (isNothing (findEvidence i state)) (DuplicateEvidenceId i)
                *> traverse_
                    (failure . pure . DuplicateEvidence . evidenceId)
                    (findEvidenceByHash (eiHash input) state)
                *> check (not (T.null (T.strip (eiOriginalName input)))) EmptyOriginalName
                *> check (eiSize input >= 0) NegativeSize
           )


validateCurrent :: EvidenceState -> EvidenceId -> Validation [EvidenceError] ()
validateCurrent state i = case findEvidence i state of
    Nothing -> failure [EvidenceNotFound i]
    Just evidence -> check (evidenceStatus evidence == Current) (NotCurrent i)


validateSubject :: EvidenceContext -> EntityRef -> Validation [EvidenceError] ()
validateSubject ctx subject
    | allowed = check (subjectExists ctx subject) (SubjectNotFound subject)
    | otherwise = failure [InvalidSubject subject]
    where
        allowed = case subject of
            RefAssessment _ -> True
            RefFact _ -> True
            RefDecision _ -> True
            RefJournal _ -> True
            RefLine _ -> True
            RefReconciliation _ -> True
            RefResource _ -> True
            _ -> False


validateLinkId :: EvidenceState -> LinkId -> Validation [EvidenceError] ()
validateLinkId state i =
    check (Map.notMember i (links state) && Map.notMember i (waivers state)) (DuplicateLinkId i)


linkEvidence
    :: EvidenceContext
    -> EvidenceState
    -> LinkId
    -> EntityRef
    -> EvidenceId
    -> Maybe Text
    -> Validation [EvidenceError] EvidenceEvent
linkEvidence ctx state i subject e note =
    EvidenceLinked (EvidenceLink i subject e Linked note)
        <$ ( validateLinkId state i
                *> validateSubject ctx subject
                *> validateCurrent state e
                *> traverse_ (failure . pure . AlreadyLinked . linkId) existing
           )
    where
        existing = find ((== e) . linkedEvidence) (findLinksOf subject state)


unlinkEvidence :: EvidenceState -> LinkId -> Reason -> Validation [EvidenceError] EvidenceEvent
unlinkEvidence state i reason = case findLink i state of
    Nothing -> failure [LinkNotFound i]
    Just link -> EvidenceUnlinked i reason <$ check (linkStatus link == Linked) (AlreadyUnlinked i)


waiveEvidence
    :: EvidenceContext
    -> EvidenceState
    -> LinkId
    -> EntityRef
    -> WaiverKind
    -> Reason
    -> Validation [EvidenceError] EvidenceEvent
waiveEvidence ctx state i subject kind reason =
    EvidenceWaived (EvidenceWaiver i subject kind reason InEffect)
        <$ ( validateLinkId state i
                *> validateSubject ctx subject
                *> traverse_ (failure . pure . AlreadyWaived . waiverId) (findActiveWaiver subject state)
                *> check noEvidence (SubjectAlreadyEvidenced subject)
           )
    where
        noEvidence = case deriveSubjectEvidenceStatus subject state of
            Evidenced _ -> False
            _ -> True


revokeWaiver :: EvidenceState -> LinkId -> Reason -> Validation [EvidenceError] EvidenceEvent
revokeWaiver state i reason = case findWaiver i state of
    Nothing -> failure [WaiverNotFound i]
    Just waiver -> EvidenceWaiverRevoked i reason <$ check (waiverStatus waiver == InEffect) (AlreadyRevoked i)


applyEvent :: EvidenceState -> EvidenceEvent -> EvidenceState
applyEvent state = \case
    EvidenceRegistered e -> state {evidences = Map.insert (evidenceId e) e (evidences state)}
    EvidenceSuperseded old new reason -> setEvidenceStatus old (Superseded new reason)
    EvidenceWithdrawn i reason -> setEvidenceStatus i (Withdrawn reason)
    EvidenceLinked link -> state {links = Map.insert (linkId link) link (links state)}
    EvidenceUnlinked i reason -> state {links = Map.adjust (\link -> link {storedLinkStatus = Unlinked reason}) i (links state)}
    EvidenceWaived waiver -> state {waivers = Map.insert (waiverId waiver) waiver (waivers state)}
    EvidenceWaiverRevoked i reason ->
        state
            { waivers = Map.adjust (\waiver -> waiver {storedWaiverStatus = Revoked reason}) i (waivers state)
            }
    where
        setEvidenceStatus i status = state {evidences = Map.adjust (\e -> e {storedEvidenceStatus = status}) i (evidences state)}
