-- | 起動の引数（設計書 11.7.1・9.9）：帳簿のフォルダと、通信の表示に何を流すか。
module Interface.CliSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.Text qualified as T

import Domain.Membership (MemberRole (..))
import Interface.Catalog.Language (Language (..))
import Interface.Catalog.Launch (launchErrorText, usageText)
import Interface.Cli
import Query.Export (ExportFormat (..))
import Query.Traceability (Direction (..))

import Domain.Actor.Registry qualified as ActorRegistry


spec :: Spec
spec = describe "parseLaunch" $ do
    it "UX-019 names an unknown command and shows usage in Japanese" $ do
        launchErrorText Japanese (UnknownCommand "unknowncmd")
            `shouldSatisfy` T.isInfixOf "unknowncmd"
        usageText Japanese `shouldSatisfy` T.isInfixOf "inspection|hledger|advisor"
        usageText Japanese `shouldSatisfy` T.isInfixOf "[--format csv|json|text|hledger]"
    it "AC-079 rejects inverted export ranges before opening a book" do
        parseInvocation
            ["compliance", "export", "--from", "2026-02-01", "--to", "2026-01-01", "--out", "new"]
            `shouldBe` Left (CommandUsage Compliance)
    it "AC-078 refuses conflicting amounts instead of dropping one" do
        parseInvocation ["evidence", "search", "--amount", "10", "--min", "2"]
            `shouldBe` Left (CommandUsage Evidence)
    it "ST2 refuses unsupported provider kinds" do
        parseInvocation ["storage", "add", "s3", "example"] `shouldBe` Left (CommandUsage Storage)
    it "ST4 parses a scoped verification" do
        parseInvocation ["storage", "verify", "--disk", "disk", "--evidence", "EVD-123456"]
            `shouldBe` Right (Originals "." (Just "disk") (VerifyElectronic (Just "EVD-123456") Nothing))
    it "T6-02 treats an incomplete init as a command usage error" $
        parseInvocation ["init"] `shouldSatisfy` \case
            Left (CommandUsage _) -> True
            _ -> False
    it "T6-03 rejects unsupported migration targets before opening a book" $
        parseInvocation ["migrate", "--to", "3"] `shouldSatisfy` \case
            Left (CommandUsage _) -> True
            _ -> False
    it "T6-02 parses peer rotate-keys with an optional book folder" $ do
        parseInvocation ["peer", "rotate-keys"] `shouldBe` Right (RotateKeysBook ".")
        parseInvocation ["peer", "rotate-keys", "--book", "books"] `shouldBe` Right (RotateKeysBook "books")
        parseInvocation ["peer", "rotate-keys", "books"] `shouldSatisfy` \case
            Left (CommandUsage _) -> True
            _ -> False
    it "opens the working folder and starts hushway by default" $
        parseLaunch [] `shouldBe` Right (Launch "." (NetworkLive "0.0.0.0:4433" []))
    it "takes the book folder, where to listen and whom to dial" $
        parseLaunch
            [ "--listen"
            , "127.0.0.1:5000"
            , "books"
            , "--dial"
            , "192.168.1.20:4433"
            , "--dial"
            , "192.168.1.21:4433"
            ]
            `shouldBe` Right (Launch "books" (NetworkLive "127.0.0.1:5000" ["192.168.1.20:4433", "192.168.1.21:4433"]))
    it "NFR-REL-005 can run without the network, or with a feed marked as a demonstration" $ do
        parseLaunch ["--offline"] `shouldBe` Right (Launch "." NetworkOff)
        parseLaunch ["--network-demo", "books"] `shouldBe` Right (Launch "books" NetworkDemo)
    it "refuses what it does not understand instead of guessing" $
        map
            (\args -> (args, parseLaunch args))
            [ ["--bogus"]
            , ["--dial"]
            , ["--listen"]
            , ["a", "b"]
            , ["--offline", "--network-demo"]
            , ["--offline", "--dial", "1.2.3.4:1"]
            , ["--network-demo", "--listen", "1.2.3.4:1"]
            , ["--listen", "1.2.3.4:1", "--listen", "1.2.3.4:2"]
            ]
            `shouldBe` [ (["--bogus"], Left (UnknownOption "--bogus"))
                       , (["--dial"], Left (MissingValue "--dial"))
                       , (["--listen"], Left (MissingValue "--listen"))
                       , (["a", "b"], Left (ExtraArgument "b"))
                       , (["--offline", "--network-demo"], Left ConflictingOptions)
                       , (["--offline", "--dial", "1.2.3.4:1"], Left ConflictingOptions)
                       , (["--network-demo", "--listen", "1.2.3.4:1"], Left ConflictingOptions)
                       , (["--listen", "1.2.3.4:1", "--listen", "1.2.3.4:2"], Left ConflictingOptions)
                       ]
    describe "owl serve and owl sync" $ do
        it "FR-SYN-009 listens on the LAN by default, for the book in the working folder" $ do
            parseInvocation ["serve"] `shouldBe` Right (ServeBook (Service "." "0.0.0.0:4433" []))
            parseInvocation ["sync", "start"] `shouldBe` Right (StartSync (Service "." "0.0.0.0:4433" []))
            parseInvocation ["sync", "stop"] `shouldBe` Right (StopSync ".")
            parseInvocation ["sync", "status"] `shouldBe` Right (ShowSync ".")
        it "takes the book, where to listen and whom to dial, in any order" $ do
            let
                service = Service "books" "127.0.0.1:5000" ["192.168.1.20:4433", "192.168.1.21:4433"]
                options =
                    [ "--dial"
                    , "192.168.1.20:4433"
                    , "--book"
                    , "books"
                    , "--listen"
                    , "127.0.0.1:5000"
                    , "--dial"
                    , "192.168.1.21:4433"
                    ]
            parseInvocation ("serve" : options) `shouldBe` Right (ServeBook service)
            parseInvocation ("sync" : "start" : options) `shouldBe` Right (StartSync service)
            parseInvocation ["sync", "stop", "--book", "books"] `shouldBe` Right (StopSync "books")
            parseInvocation ["sync", "status", "--book", "books"] `shouldBe` Right (ShowSync "books")
        it "reads back the options it hands to the process it starts" $ do
            let
                service = Service "books" "127.0.0.1:5000" ["192.168.1.20:4433", "192.168.1.21:4433"]
            parseInvocation (["serve", "--book", "books"] <> serviceOptions service)
                `shouldBe` Right (ServeBook service)
        it "refuses what it does not understand instead of opening a folder of that name" $ do
            map
                parseInvocation
                [ ["serve", "books"]
                , ["serve", "--offline"]
                , ["serve", "--listen"]
                , ["serve", "--book", "a", "--book", "b"]
                , ["serve", "--listen", "--dial"]
                ]
                `shouldBe` replicate 5 (Left (CommandUsage Serve))
            map
                parseInvocation
                [ ["sync"]
                , ["sync", "resolve"]
                , ["sync", "stop", "--dial", "1.2.3.4:1"]
                , ["sync", "status", "books"]
                , ["sync", "start", "--offline"]
                ]
                `shouldBe` replicate 5 (Left (CommandUsage Sync))
    describe "owl sync conflicts, resolve and quarantine" $ do
        it "FR-DST-008 parses conflicts with an optional book" $ do
            parseInvocation ["sync", "conflicts"] `shouldBe` Right (SyncConflicts ".")
            parseInvocation ["sync", "conflicts", "--book", "books"]
                `shouldBe` Right (SyncConflicts "books")
        it "FR-DST-008 parses resolve with keep, reason and book in any order" $ do
            parseInvocation ["sync", "resolve", "--keep", "TX-12345678", "--reason", "こちらを残す"]
                `shouldBe` Right (ResolveSync "." "TX-12345678" "こちらを残す")
            parseInvocation
                ["sync", "resolve", "--reason", "理由", "--book", "books", "--keep", "TX-12345678"]
                `shouldBe` Right (ResolveSync "books" "TX-12345678" "理由")
        it "FR-SYN-005 parses quarantine list and discard, with force only for discard" $ do
            parseInvocation ["sync", "quarantine"] `shouldBe` Right (SyncQuarantine "." Nothing False)
            parseInvocation ["sync", "quarantine", "--discard", "abc123", "--book", "books"]
                `shouldBe` Right (SyncQuarantine "books" (Just "abc123") False)
            parseInvocation ["sync", "quarantine", "--force", "--discard", "abc123"]
                `shouldBe` Right (SyncQuarantine "." (Just "abc123") True)
        it "refuses missing keep or reason, blank reasons and stray force" $
            map
                parseInvocation
                [ ["sync", "resolve", "--keep", "TX-1"]
                , ["sync", "resolve", "--reason", "理由"]
                , ["sync", "resolve", "--keep", "TX-1", "--reason", "  "]
                , ["sync", "resolve", "--keep", "TX-1", "--keep", "TX-2", "--reason", "理由"]
                , ["sync", "quarantine", "--force"]
                , ["sync", "quarantine", "--discard"]
                , ["sync", "conflicts", "books"]
                ]
                `shouldBe` replicate 7 (Left (CommandUsage Sync))
    describe "owl evidence fetch" $ do
        it "FR-EVD-011 parses fetch with from, dial, disk and book in any order" $ do
            parseInvocation ["evidence", "fetch", "EVD-12345678"]
                `shouldBe` Right (FetchEvidence "." Nothing "EVD-12345678" Nothing [])
            parseInvocation
                [ "evidence"
                , "fetch"
                , "EVD-12345678"
                , "--dial"
                , "192.168.1.20:4433"
                , "--from"
                , "PEER-12345678"
                , "--disk"
                , "disk"
                , "--dial"
                , "192.168.1.21:4433"
                , "--book"
                , "books"
                ]
                `shouldBe` Right
                    ( FetchEvidence
                        "books"
                        (Just "disk")
                        "EVD-12345678"
                        (Just "PEER-12345678")
                        ["192.168.1.20:4433", "192.168.1.21:4433"]
                    )
        it "FR-EVD-011 refuses a missing id, repeated options and extra arguments" $
            map
                parseInvocation
                [ ["evidence", "fetch"]
                , ["evidence", "fetch", "--from", "PEER-1"]
                , ["evidence", "fetch", "EVD-1", "extra"]
                , ["evidence", "fetch", "EVD-1", "--from", "PEER-1", "--from", "PEER-2"]
                , ["evidence", "fetch", "EVD-1", "--dial"]
                , ["evidence", "fetch", "EVD-1", "--bogus", "x"]
                ]
                `shouldBe` replicate 6 (Left (CommandUsage Evidence))
    describe "owl explore" $ do
        it "FR-SRH-001 takes the words to search for, in the working folder, with ten candidates by default" $
            parseInvocation ["explore", "コピー用紙"] `shouldBe` Right (ExploreBook "." "コピー用紙" 10)
        it "FR-SRH-005 takes the limit and the book in any order" $ do
            parseInvocation ["explore", "--limit", "5", "電気", "--book", "books"]
                `shouldBe` Right (ExploreBook "books" "電気" 5)
            parseInvocation ["explore", "--book", "books", "電気", "--limit", "50"]
                `shouldBe` Right (ExploreBook "books" "電気" 50)
        it "FR-SRH-005 leaves the range of the limit to the query, which explains it" $
            parseInvocation ["explore", "電気", "--limit", "0"] `shouldBe` Right (ExploreBook "." "電気" 0)
        it "FR-SRH-005 refuses a missing text, a second text, a bad limit and repeated options" $
            map
                parseInvocation
                [ ["explore"]
                , ["explore", "--limit", "5"]
                , ["explore", "a", "b"]
                , ["explore", "a", "--limit", "ten"]
                , ["explore", "a", "--limit"]
                , ["explore", "a", "--limit", "1", "--limit", "2"]
                , ["explore", "a", "--book", "x", "--book", "y"]
                , ["explore", "a", "--offline"]
                ]
                `shouldBe` replicate 8 (Left (CommandUsage Explore))
    describe "owl peer" $ do
        it "FR-MEM-001 parses invite with defaults and options" $ do
            parseInvocation ["peer", "invite"]
                `shouldBe` Right (Peers "." (InvitePeerAction Nothing Nothing Bookkeeper))
            parseInvocation
                [ "peer"
                , "invite"
                , "--role"
                , "viewer"
                , "--listen"
                , "0.0.0.0:5000"
                , "--address"
                , "192.168.1.12:5000"
                , "--book"
                , "books"
                ]
                `shouldBe` Right
                    (Peers "books" (InvitePeerAction (Just "0.0.0.0:5000") (Just "192.168.1.12:5000") Viewer))
        it "FR-MEM-001 parses join and hides the code in Show" $ do
            parseInvocation ["peer", "join", "owl-peer-invite/1.secret"]
                `shouldBe` Right (Peers "." (JoinPeerAction (SecretText "owl-peer-invite/1.secret")))
            show (SecretText "owl-peer-invite/1.secret") `shouldNotContain` "secret"
        it "FR-MEM-002 parses list, show, role and revoke" $ do
            parseInvocation ["peer", "list"] `shouldBe` Right (Peers "." ListPeersAction)
            parseInvocation ["peer", "show"] `shouldBe` Right (Peers "." (ShowPeerAction Nothing))
            parseInvocation ["peer", "show", "PEER-12345678"]
                `shouldBe` Right (Peers "." (ShowPeerAction (Just "PEER-12345678")))
            parseInvocation ["peer", "role", "PEER-12345678", "owner"]
                `shouldBe` Right (Peers "." (ChangePeerRoleAction "PEER-12345678" Owner))
            parseInvocation ["peer", "revoke", "PEER-12345678", "--reason", "紛失"]
                `shouldBe` Right (Peers "." (RevokePeerAction "PEER-12345678" "紛失"))
        it "FR-MEM-003 refuses unknown roles, missing reasons and unknown subcommands" $
            map
                parseInvocation
                [ ["peer"]
                , ["peer", "bogus"]
                , ["peer", "invite", "--role", "admin"]
                , ["peer", "invite", "--role"]
                , ["peer", "join"]
                , ["peer", "join", "a", "b"]
                , ["peer", "list", "extra"]
                , ["peer", "role", "PEER-1"]
                , ["peer", "role", "PEER-1", "admin"]
                , ["peer", "revoke", "PEER-1"]
                , ["peer", "revoke", "PEER-1", "--reason"]
                , ["peer", "list", "--book", "x", "--book", "y"]
                ]
                `shouldBe` replicate 12 (Left (CommandUsage Peer))
        it "keeps recover and rotate-keys" $ do
            parseInvocation ["peer", "recover"] `shouldBe` Right (RecoverBook ".")
            parseInvocation ["peer", "rotate-keys", "--book", "books"]
                `shouldBe` Right (RotateKeysBook "books")

    describe "owl actor / signin / signout / whoami（設計書 6.25.7）" $ do
        it "FR-ACT-001 parses setup, invite, join, list, show, role, retire, revoke and policy" $ do
            parseInvocation ["actor", "setup", "Alice"]
                `shouldBe` Right (Actors "." (SetupActorAction "Alice" False Nothing False))
            parseInvocation
                ["actor", "setup", "Alice", "--passkey", "--label", "phone", "--require-approval"]
                `shouldBe` Right (Actors "." (SetupActorAction "Alice" True (Just "phone") True))
            parseInvocation ["actor", "invite", "Bob", "--role", "owner"]
                `shouldBe` Right (Actors "." (InviteActorAction "Bob" ActorRegistry.Owner))
            parseInvocation ["actor", "invite", "--passkey-for", "ACT-12345678"]
                `shouldBe` Right (Actors "." (InvitePasskeyAction "ACT-12345678"))
            parseInvocation ["actor", "join", "owl-actor-invite/1.secret"]
                `shouldBe` Right
                    (Actors "." (JoinActorAction (SecretText "owl-actor-invite/1.secret") Nothing))
            parseInvocation ["actor", "list"] `shouldBe` Right (Actors "." ListActorsAction)
            parseInvocation ["actor", "show", "Alice"]
                `shouldBe` Right (Actors "." (ShowActorAction (Just "Alice")))
            parseInvocation ["actor", "role", "Alice", "member"]
                `shouldBe` Right (Actors "." (ChangeActorRoleAction "Alice" ActorRegistry.Member))
            parseInvocation ["actor", "retire", "Alice", "--reason", "退職"]
                `shouldBe` Right (Actors "." (RetireActorAction "Alice" "退職"))
            parseInvocation ["actor", "passkey", "revoke", "Alice", "phone", "--reason", "紛失"]
                `shouldBe` Right (Actors "." (RevokePasskeyAction "Alice" "phone" "紛失"))
            parseInvocation ["actor", "policy", "require"]
                `shouldBe` Right (Actors "." (ActorPolicyAction True))
            parseInvocation ["actor", "policy", "optional", "--book", "books"]
                `shouldBe` Right (Actors "books" (ActorPolicyAction False))
        it "FR-ACT-010 parses signin, signout and whoami" $ do
            parseInvocation ["signin"] `shouldBe` Right (SignInBook "." Nothing)
            parseInvocation ["signin", "Alice", "--book", "books"]
                `shouldBe` Right (SignInBook "books" (Just "Alice"))
            parseInvocation ["signout"] `shouldBe` Right (SignOutBook ".")
            parseInvocation ["whoami", "--book", "books"] `shouldBe` Right (WhoAmIBook "books")
        it "FR-ACT-001 refuses unknown subcommands, roles and missing reasons" $
            map
                parseInvocation
                [ ["actor"]
                , ["actor", "bogus"]
                , ["actor", "setup"]
                , ["actor", "invite", "Bob", "--role", "admin"]
                , ["actor", "retire", "Alice"]
                , ["actor", "passkey", "revoke", "Alice", "phone"]
                , ["actor", "policy", "sometimes"]
                , ["actor", "list", "--passkey"]
                ]
                `shouldBe` replicate 8 (Left (CommandUsage Actor))

    describe "owl trace / graph / explain（設計書 6.13・11.2）" $ do
        it "FR-TRC-011 parses trace with direction and book" $ do
            parseInvocation ["trace", "JE-12345678"]
                `shouldBe` Right (ExplainBook "." (TraceAction "JE-12345678" Both))
            parseInvocation ["trace", "JE-12345678/2", "--up", "--book", "books"]
                `shouldBe` Right (ExplainBook "books" (TraceAction "JE-12345678/2" Upstream))
            parseInvocation ["trace", "EVD-12345678", "--down"]
                `shouldBe` Right (ExplainBook "." (TraceAction "EVD-12345678" Downstream))
        it "FR-GRP-008 FR-GRP-010 parses graph depth, limit, direction and as-of" $ do
            parseInvocation ["graph", "JE-12345678/2"]
                `shouldBe` Right (ExplainBook "." (GraphAction "JE-12345678/2" 10 50 Both AsOfCurrent))
            parseInvocation
                ["graph", "JE-12345678", "--depth", "3", "--limit", "5", "--as-of", "2027-02-28"]
                `shouldBe` Right
                    ( ExplainBook
                        "."
                        (GraphAction "JE-12345678" 3 5 Both (AsOfDayInput (fromGregorian 2027 2 28)))
                    )
            parseInvocation ["graph", "JE-12345678", "--at", "TX-12345678"]
                `shouldBe` Right
                    (ExplainBook "." (GraphAction "JE-12345678" 10 50 Both (AsOfTxInput "TX-12345678")))
        it "FR-TRC-013 parses explain for a record, a balance and a figure" $ do
            parseInvocation ["explain", "DEC-12345678"]
                `shouldBe` Right (ExplainBook "." (ExplainAction (ExplainEntity "DEC-12345678")))
            parseInvocation ["explain", "balance", "2012", "--as-of", "2027-12-31"]
                `shouldBe` Right
                    ( ExplainBook
                        "."
                        (ExplainAction (ExplainBalance "2012" (Just (fromGregorian 2027 12 31))))
                    )
            parseInvocation ["explain", "figure", "RPT-12345678", "account:2012"]
                `shouldBe` Right
                    (ExplainBook "." (ExplainAction (ExplainFigure "RPT-12345678" "account:2012")))
        it "refuses malformed trace, graph and explain arguments" $
            map
                parseInvocation
                [ ["trace"]
                , ["trace", "a", "b"]
                , ["trace", "a", "--up", "--down"]
                , ["trace", "a", "--bogus"]
                , ["graph"]
                , ["graph", "a", "--depth", "deep"]
                , ["graph", "a", "--as-of", "2027-02-28", "--at", "TX-12345678"]
                , ["graph", "a", "--as-of", "not-a-date"]
                , ["explain"]
                , ["explain", "balance"]
                , ["explain", "figure", "RPT-12345678"]
                , ["explain", "a", "b", "c"]
                ]
                `shouldSatisfy` all \case
                    Left (CommandUsage _) -> True
                    _ -> False

    describe "owl export（設計書 10.4）" $ do
        it "FR-EXP-002 parses journal with CSV by default and filters in any order" $ do
            parseInvocation ["export", "journal"]
                `shouldBe` Right
                    ( ExportBook
                        "."
                        (ExportAction ExportJournal Nothing ExportCsv Nothing Nothing Nothing Nothing Nothing Nothing Nothing)
                    )
            parseInvocation
                [ "export"
                , "journal"
                , "--counterparty"
                , "CP-12345678"
                , "--out"
                , "journal.json"
                , "--format"
                , "json"
                , "--from"
                , "2027-02-01"
                , "--to"
                , "2027-02-28"
                , "--account"
                , "2012"
                , "--book"
                , "books"
                ]
                `shouldBe` Right
                    ( ExportBook
                        "books"
                        ( ExportAction
                            ExportJournal
                            Nothing
                            ExportJson
                            (Just "journal.json")
                            Nothing
                            (Just (fromGregorian 2027 2 1))
                            (Just (fromGregorian 2027 2 28))
                            Nothing
                            (Just "2012")
                            (Just "CP-12345678")
                        )
                    )
        it "FR-EXP-003 FR-EXP-004 FR-EXP-001 parses report, trace and all with their formats" $ do
            parseInvocation ["export", "report", "RPT-12345678", "--format", "text", "--period", "2027-03"]
                `shouldBe` Right
                    ( ExportBook
                        "."
                        ( ExportAction
                            ExportReport
                            (Just "RPT-12345678")
                            ExportText
                            Nothing
                            (Just "2027-03")
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                        )
                    )
            parseInvocation ["export", "trace", "JE-12345678", "--at", "TX-12345678"]
                `shouldBe` Right
                    ( ExportBook
                        "."
                        ( ExportAction
                            ExportTrace
                            (Just "JE-12345678")
                            ExportJson
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                            (Just "TX-12345678")
                            Nothing
                            Nothing
                        )
                    )
            parseInvocation ["export", "all", "--out", "all.json"]
                `shouldBe` Right
                    ( ExportBook
                        "."
                        ( ExportAction
                            ExportAll
                            Nothing
                            ExportJson
                            (Just "all.json")
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                        )
                    )
        it "FR-EXP-005 refuses conflicting, inverted and inapplicable options" $
            map
                parseInvocation
                [ ["export"]
                , ["export", "bogus"]
                , ["export", "journal", "JE-12345678"]
                , ["export", "all", "JE-12345678"]
                , ["export", "trace", "--format", "csv"]
                , ["export", "all", "--format", "text"]
                , ["export", "journal", "--format", "text"]
                , ["export", "journal", "--format", "xml"]
                , ["export", "journal", "--period", "2027-02", "--from", "2027-02-01"]
                , ["export", "journal", "--from", "2027-02-28", "--to", "2027-02-01"]
                , ["export", "journal", "--period", "2027-13"]
                , ["export", "journal", "--period", "2027-2"]
                , ["export", "report", "--counterparty", "CP-12345678"]
                , ["export", "trace", "--account", "2012"]
                , ["export", "journal", "--out"]
                , ["export", "journal", "--out", "a", "--out", "b"]
                , ["export", "journal", "--bogus", "x"]
                , ["export", "journal", "--from", "not-a-date"]
                ]
                `shouldBe` replicate 18 (Left (CommandUsage Export))
        it "T15-01 T15-02 T15-03 parses inspection, hledger and advisor exports" $ do
            parseInvocation ["export", "inspection"]
                `shouldBe` Right
                    ( ExportBook
                        "."
                        ( ExportAction
                            ExportInspection
                            Nothing
                            ExportJson
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                        )
                    )
            parseInvocation ["export", "hledger", "--format", "hledger", "--out", "books.journal"]
                `shouldBe` Right
                    ( ExportBook
                        "."
                        ( ExportAction
                            ExportHledger
                            Nothing
                            ExportHledgerFormat
                            (Just "books.journal")
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                        )
                    )
            parseInvocation ["export", "advisor", "blue-return", "--format", "text"]
                `shouldBe` Right
                    ( ExportBook
                        "."
                        ( ExportAction
                            ExportAdvisor
                            (Just "blue-return")
                            ExportText
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                            Nothing
                        )
                    )
            map
                parseInvocation
                [ ["export", "inspection", "--format", "csv"]
                , ["export", "inspection", "--account", "2012"]
                , ["export", "hledger", "--format", "json"]
                , ["export", "hledger", "--counterparty", "CP-12345678"]
                , ["export", "advisor", "bogus"]
                , ["export", "advisor", "blue-return", "--account", "2012"]
                ]
                `shouldBe` replicate 6 (Left (CommandUsage Export))
