-- | 起動の引数（設計書 11.7.1・9.9）：帳簿のフォルダと、通信の表示に何を流すか。
module Interface.CliSpec (spec) where

import Test.Hspec

import Interface.Cli


spec :: Spec
spec = describe "parseLaunch" $ do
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
