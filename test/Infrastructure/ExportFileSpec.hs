{- | エクスポートの符号化と書込（設計書 10.4・12 章）。

UTF-8・改行 LF・CSV の引用と数式注入の防止・JSON の文字列逃避を検証し、
書込が既存ファイルを上書きせず、帳簿フォルダの中にも書かないことを検証する。
-}
module Infrastructure.ExportFileSpec (spec) where

import System.Directory (createDirectory, doesFileExist)
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Infrastructure.ExportFile
import Query.Export
import Support.TempDir (withTempDir)


csvDocument :: ExportDocument
csvDocument =
    ExportDocument {
        documentKind = "journal"
        , documentFormat = ExportCsv
        , documentTable =
            Just
                ( ExportTable
                    ["description", "amount_minor", "note"]
                    [ [ValueText "機材, \"特注\"\n二行目", ValueText "100000", ValueText "=SUM(A1:A2)"]
                    , [ValueText "+危険", ValueText "-500", ValueText "@参照"]
                    , [ValueText "通常", ValueInteger 42, ValueNull]
                    ]
                )
        , documentJson = Nothing
        , documentText = Nothing
        , documentRows = 3
        , documentOmissions = []
        }


jsonDocument :: ExportDocument
jsonDocument =
    ExportDocument {
        documentKind = "journal"
        , documentFormat = ExportJson
        , documentTable = Nothing
        , documentJson =
            Just
                ( ValueObject
                    [ ("kind", ValueText "journal")
                    , ("amount_minor", ValueText "123456789012345678901234567890")
                    , ("description", ValueText "引用\"と\\と改行\nと制御\SOH\&T")
                    , ("rows", ValueList [ValueInteger 1, ValueBool True, ValueNull])
                    ]
                )
        , documentText = Nothing
        , documentRows = 1
        , documentOmissions = []
        }


spec :: Spec
spec = do
    describe "renderExport CSV" do
        it "FR-EXP-006 writes UTF-8 with LF, leading comments and RFC 4180 quoting" do
            let
                bytes = renderExport ["写しであり正本ではありません", "平文です"] csvDocument
                text = TE.decodeUtf8 bytes
            BS.isInfixOf "\r" bytes `shouldBe` False
            text
                `shouldBe` "# 写しであり正本ではありません\n\
                           \# 平文です\n\
                           \description,amount_minor,note\n\
                           \\"機材, \"\"特注\"\"\n二行目\",100000,'=SUM(A1:A2)\n\
                           \'+危険,-500,'@参照\n\
                           \通常,42,\n"
        it "keeps a comment on one line even if it contains a newline" do
            let
                text = TE.decodeUtf8 (renderExport ["一行目\n二行目"] csvDocument)
            text `shouldSatisfy` T.isPrefixOf "# 一行目 二行目\n"

    describe "renderExport JSON" do
        it "writes deterministic pretty JSON with escaped strings and a final LF" do
            let
                bytes = renderExport ["コメントは封筒に入る"] jsonDocument
                text = TE.decodeUtf8 bytes
            BS.isInfixOf "\r" bytes `shouldBe` False
            text
                `shouldBe` "{\n\
                           \  \"kind\": \"journal\",\n\
                           \  \"amount_minor\": \"123456789012345678901234567890\",\n\
                           \  \"description\": \"引用\\\"と\\\\と改行\\nと制御\\u0001T\",\n\
                           \  \"rows\": [\n\
                           \    1,\n\
                           \    true,\n\
                           \    null\n\
                           \  ]\n\
                           \}\n"

    describe "writeExport" do
        it "writes a new file outside the book" $
            withTempDir \dir -> do
                let
                    book = dir </> "book"
                    out = dir </> "journal.csv"
                createDirectory book
                writeExport book out "a,b\n" `shouldReturn` Right ()
                BS.readFile out `shouldReturn` "a,b\n"
        it "refuses to overwrite an existing file and leaves it unchanged" $
            withTempDir \dir -> do
                let
                    book = dir </> "book"
                    out = dir </> "journal.csv"
                createDirectory book
                BS.writeFile out (TE.encodeUtf8 "元の内容")
                result <- writeExport book out (TE.encodeUtf8 "新しい内容")
                result `shouldBe` Left (OutputExists out)
                BS.readFile out `shouldReturn` TE.encodeUtf8 "元の内容"
        it "refuses to write inside the book folder" $
            withTempDir \dir -> do
                let
                    book = dir </> "book"
                    out = book </> "journal.csv"
                createDirectory book
                result <- writeExport book out "a,b\n"
                result `shouldBe` Left (OutputInsideBook out)
                doesFileExist out `shouldReturn` False
        it "refuses a missing parent folder and a directory as the output" $
            withTempDir \dir -> do
                let
                    book = dir </> "book"
                    missing = dir </> "missing" </> "journal.csv"
                createDirectory book
                writeExport book missing "x"
                    `shouldReturn` Left (OutputParentMissing missing)
                writeExport book dir "x" `shouldReturn` Left (OutputIsDirectory dir)
