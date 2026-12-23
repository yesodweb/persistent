module Database.Persist.Sql.RawSpec where

import Control.Exception (evaluate)
import Control.Monad (forM_)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Text as T
import Database.Persist.Sql.Raw.Internal
import Database.Persist.Sql.Raw.Internal.QQ (SqlPart (..), renderQuery)
import Database.Persist.Types (PersistException (PersistInvalidField))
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
        it "treats a bare carriage return as a comment terminator only on PostgreSQL" $ do
            let
                render dialect = substituteEntityPlaceholdersWith dialect ["a.id"] "SELECT -- \r??\n??"
            render (PostgreSQL True) `shouldBe` "SELECT -- \ra.id\n??"
            render SQLite `shouldBe` "SELECT -- \r??\na.id"
            render (MySQL False False) `shouldBe` "SELECT -- \r??\na.id"
        it "rejects queries whose only entity placeholder is quoted" $
            evaluate (substituteEntityPlaceholders ["a.id"] "SELECT '??'")
                `shouldThrow` errorCall "rawSql: missing '??' entity placeholders (1 remaining)"

    describe "renderQuery" $ do
        it "renders placeholders without inspecting parameter contents" $ do
            let
                value = error "renderer forced a parameter"
                pair = value :| [value]
                parts =
                    [ SqlText "WITH t(a,b) AS (VALUES "
                    , SqlRows (pair :| [pair])
                    , SqlText ") SELECT "
                    , SqlParam value
                    , SqlText " FROM t WHERE a IN "
                    , SqlValues pair
                    ]
            forM_ [SQLite, PostgreSQL True, MySQL False False] $ \dialect ->
                renderQuery dialect parts []
                    `shouldBe` "WITH t(a,b) AS (VALUES (?,?),(?,?)) SELECT ? FROM t WHERE a IN (?,?)"
        it "rejects value splices in strings, identifiers and ordinary comments" $ do
            let
                invalid (PersistInvalidField _) = True
                invalid _ = False
                values = () :| []
                splices = [SqlParam (), SqlValues values, SqlRows (values :| [])]
                check dialect prefix suffix =
                    forM_ splices $ \splice ->
                        evaluate (renderQuery dialect [SqlText prefix, splice, SqlText suffix] [])
                            `shouldThrow` invalid
            check SQLite "SELECT '" "'"
            check SQLite "SELECT [" "]"
            check (PostgreSQL True) "SELECT $tag$" "$tag$"
            check (PostgreSQL True) "SELECT /* " " */ 1"
            check (MySQL False False) "SELECT 1 # " "\n"
            check (MySQL False False) "SELECT `" "`"
        it "keeps a comment open across an identifier splice" $
            renderQuery
                (PostgreSQL True)
                [ SqlText "SELECT /* "
                , SqlText "\"person\""
                , SqlText " ?? */ doc @? "
                , SqlParam ()
                , SqlText ", ??"
                ]
                ["person.id"]
                `shouldBe` "SELECT /* \"person\" ?? */ doc @?? ?, person.id"
        it "does not manufacture an entity placeholder from an operator" $
            evaluate (renderQuery (PostgreSQL True) [SqlText "SELECT doc ? 'key'"] ["a.id"])
                `shouldThrow` errorCall "rawSql: missing '??' entity placeholders (1 remaining)"
        it "keeps existing operator escapes and generated placeholders" $
            renderQuery
                (PostgreSQL True)
                [SqlText "SELECT doc ??| ARRAY['a'] AND id IN ", SqlValues (() :| [()])]
                []
                `shouldBe` "SELECT doc ??| ARRAY['a'] AND id IN (?,?)"

    describe "escapePostgresqlPlaceholders" $ do
        it "preserves previously escaped question marks and JSON operators" $
            escapePostgresqlPlaceholders "SELECT '?', '??', doc ?? ?, doc ??| ?, doc ??& ?"
                `shouldBe` "SELECT '??', '??', doc ?? ?, doc ??| ?, doc ??& ?"
        it "handles escaped quotes and dollar-quoted strings" $
            escapePostgresqlPlaceholders "SELECT E'it\\'s?', $$?$$, $tag$'?$tag$, ?"
                `shouldBe` "SELECT E'it\\'s??', $$??$$, $tag$'??$tag$, ?"
        it "allows backtick operators and non-ASCII dollar quote tags" $
            escapePostgresqlPlaceholders "SELECT 2 ` ?, $€$who's asking?$€$, ?"
                `shouldBe` "SELECT 2 ` ?, $€$who's asking??$€$, ?"
        it "carries an escape prefix across line comments and multiple continuations" $
            escapePostgresqlPlaceholders "SELECT e'it' -- ?\r\n  -- ?\n '\\'s'\n '\\'?', ?"
                `shouldBe` "SELECT e'it' -- ??\r\n  -- ??\n '\\'s'\n '\\'??', ?"
        it "leaves a subsequent ordinary string and array subscript independent" $
            escapePostgresqlPlaceholders "SELECT E'it\\'s?',\n'a\\', ARRAY[?]"
                `shouldBe` "SELECT E'it\\'s??',\n'a\\', ARRAY[?]"
        it "keeps comments from changing the position of parameters" $
            escapePostgresqlPlaceholders "SELECT /* don't ? /* ? */ */ ?, -- '?'\n ?"
                `shouldBe` "SELECT /* don't ?? /* ?? */ */ ?, -- '??'\n ?"
        it "leaves unterminated nested comments for the server to diagnose" $ do
            let
                prefix = "SELECT ? " <> T.replicate 32 "/* "
            escapePostgresqlPlaceholders (prefix <> "?") `shouldBe` (prefix <> "??")
