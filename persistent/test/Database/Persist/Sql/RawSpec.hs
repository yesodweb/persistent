module Database.Persist.Sql.RawSpec where

import Control.Exception (evaluate)
import qualified Data.Text as T
import Database.Persist.Sql.Raw.Internal
import Database.Persist.Sql.Raw.Internal.QQ (SqlPart (..), renderQuery)
import Test.Hspec

spec :: Spec
spec = describe "Sql.Raw" $ do
    describe "substituteEntityPlaceholders" $ do
        it "ignores quoted text and uses the result type's column order" $
            substituteEntityPlaceholders
                ["a.id", "b.id"]
                "SELECT 'it''s ??', ??, \"??\", ??"
                `shouldBe` "SELECT 'it''s ??', a.id, \"??\", b.id"
        it "leaves additional question marks for the driver" $
            substituteEntityPlaceholders ["a.id"] "SELECT ?? WHERE doc ?? ?"
                `shouldBe` "SELECT a.id WHERE doc ?? ?"
        it "rejects queries whose only entity placeholder is quoted" $
            evaluate (substituteEntityPlaceholders ["a.id"] "SELECT '??'")
                `shouldThrow` errorCall "rawSql: missing '??' entity placeholders (1 remaining)"

    describe "renderQuery" $ do
        it "keeps a comment open across an identifier splice" $
            renderQuery
                "postgresql"
                [ SqlText "SELECT /* "
                , SqlText "\"person\""
                , SqlText " ?? */ doc @? "
                , SqlParams "?"
                , SqlText ", ??"
                ]
                ["person.id"]
                `shouldBe` "SELECT /* \"person\" ?? */ doc @?? ?, person.id"
        it "does not manufacture an entity placeholder from an operator" $
            evaluate (renderQuery "postgresql" [SqlText "SELECT doc ? 'key'"] ["a.id"])
                `shouldThrow` errorCall "rawSql: missing '??' entity placeholders (1 remaining)"
        it "keeps existing operator escapes and generated placeholders" $
            renderQuery
                "postgresql"
                [SqlText "SELECT doc ??| ARRAY['a'] AND id IN ", SqlParams "(?,?)"]
                []
                `shouldBe` "SELECT doc ??| ARRAY['a'] AND id IN (?,?)"

    describe "escapePostgresqlPlaceholders" $ do
        it "preserves previously escaped question marks and JSON operators" $
            escapePostgresqlPlaceholders "SELECT '?', '??', doc ?? ?, doc ??| ?, doc ??& ?"
                `shouldBe` "SELECT '??', '??', doc ?? ?, doc ??| ?, doc ??& ?"
        it "handles escaped quotes and dollar-quoted strings" $
            escapePostgresqlPlaceholders "SELECT E'it\\'s?', $$?$$, $tag$'?$tag$, ?"
                `shouldBe` "SELECT E'it\\'s??', $$??$$, $tag$'??$tag$, ?"
        it "keeps comments from changing the position of parameters" $
            escapePostgresqlPlaceholders "SELECT /* don't ? /* ? */ */ ?, -- '?'\n ?"
                `shouldBe` "SELECT /* don't ?? /* ?? */ */ ?, -- '??'\n ?"
        it "leaves unterminated nested comments for the server to diagnose" $ do
            let
                prefix = "SELECT ? " <> T.replicate 32 "/* "
            escapePostgresqlPlaceholders (prefix <> "?") `shouldBe` (prefix <> "??")
