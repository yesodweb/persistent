module Database.Persist.Sql.RawSpec where

import Control.Exception (evaluate)
import Data.Int (Int64)
import qualified Data.Text as T
import Database.Persist.Sql.Raw.Internal
import System.Mem (getAllocationCounter)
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
        it "recognizes a comment opening across the scan boundary" $ do
            let
                prefix = T.replicate 8191 " " <> "/"
            escapePostgresqlPlaceholders (prefix <> "* ? */ SELECT ?")
                `shouldBe` (prefix <> "* ?? */ SELECT ?")
            substituteEntityPlaceholders ["items.id"] (prefix <> "* ?? */ SELECT ??")
                `shouldBe` (prefix <> "* ?? */ SELECT items.id")
        it "tracks escaped delimiters and nested comments after a quoted mark" $ do
            let
                query mark =
                    "SELECT E'first"
                        <> mark
                        <> "\\'second"
                        <> mark
                        <> "', ? /* "
                        <> mark
                        <> " /* inner */ "
                        <> mark
                        <> " */ , ?"
            escapePostgresqlPlaceholders (query "?") `shouldBe` query "??"
        it "leaves unterminated nested comments for the server to diagnose" $ do
            let
                prefix = "SELECT ? " <> T.replicate 32 "/* "
            escapePostgresqlPlaceholders (prefix <> "?") `shouldBe` (prefix <> "??")

    describe "allocations for wide SELECTs" $ do
        let
            cols =
                T.intercalate ", " $
                    map (\i -> "\"items\".\"col_" <> T.pack (show i) <> "\"") [1 .. 400 :: Int]
            sql =
                "SELECT "
                    <> cols
                    <> " FROM \"items\" WHERE \"status\" <> 'it''s archived'"
                    <> " -- filter: don't match deleted\n"
                    <> " AND \"id\" IN (?, ?, ?)"
                    <> " /*action='getItem',route='/v1/items',traceparent='00-4bf92f3577b34da6'*/"
        it "passes through ordinary parameterized SQL without tokenizing each column" $
            checkAllocation 80 escapePostgresqlPlaceholders sql sql
        it "only splits where needed to escape quoted question marks" $
            checkAllocation
                192
                escapePostgresqlPlaceholders
                (sql <> " AND name = '?'")
                (sql <> " AND name = '??'")
        it "escapes repeated marks together inside a literal and a comment" $ do
            let
                query mark =
                    "SELECT '"
                        <> T.replicate 1000 ("Why" <> mark <> " ")
                        <> "', ? /* "
                        <> T.replicate 1000 ("/items" <> mark <> "page=1 ")
                        <> " */"
            checkAllocation 192 escapePostgresqlPlaceholders (query "?") (query "??")
        it "avoids rescanning a large dollar quote before falling back" $ do
            let
                sql = "SELECT $payload$" <> T.replicate 16384 "x" <> "$payload$, ?"
            checkAllocation 192 escapePostgresqlPlaceholders sql sql
        it "keeps long IN lists together when a trace comment needs escaping" $
            checkTracedBinds "SELECT 1 WHERE id IN (" "?" ")"
        it "keeps VALUES rows together when a trace comment needs escaping" $
            checkTracedBinds "INSERT INTO t(a,b) VALUES " "(?,?)" " RETURNING id"
        it "expands entity selections before statement caching" $
            checkAllocation
                80
                (substituteEntityPlaceholders ["items.id"])
                ("SELECT ??, " <> cols)
                ("SELECT items.id, " <> cols)

checkTracedBinds :: T.Text -> T.Text -> T.Text -> Expectation
checkTracedBinds sqlStart item sqlEnd = do
    let
        binds = T.intercalate "," (replicate 10000 item)
        prefix = sqlStart <> binds <> sqlEnd <> " /* route=/items"
    checkAllocation
        192
        escapePostgresqlPlaceholders
        (prefix <> "?limit=10 */")
        (prefix <> "??limit=10 */")

-- CI disables optimization. Allow for the Text fold and, when escaping
-- quoted marks, the additional cost of Text.break in these builds.
checkAllocation
    :: Int64 -> (T.Text -> T.Text) -> T.Text -> T.Text -> Expectation
checkAllocation bytesPerChar render sql expected = do
    size <- evaluate (T.length sql)
    _ <- measure render sql
    (out, allocated) <- measure render sql
    out `shouldBe` expected
    allocated `shouldSatisfy` (<= bytesPerChar * fromIntegral size)

{-# NOINLINE measure #-}
measure :: (T.Text -> T.Text) -> T.Text -> IO (T.Text, Int64)
measure render sql = do
    start <- getAllocationCounter
    out <- evaluate (render sql)
    _ <- evaluate (T.length out)
    end <- getAllocationCounter
    pure (out, start - end)
