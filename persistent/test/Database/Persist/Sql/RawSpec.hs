module Database.Persist.Sql.RawSpec where

import Control.Exception (evaluate)
import qualified Data.Text as T
import Database.Persist.Sql (PersistValue (..), RawSql (..), Single (..))
import Database.Persist.Sql.Raw.Internal
import Test.Hspec

spec :: Spec
spec = describe "Sql.Raw" $ do
    describe "rawSqlProcessRow" $ do
        it "keeps same-typed columns in order across nested pairs and tuples" $ do
            let
                cell = Single . PersistInt64
                expected = (((cell 1, cell 2), (cell 3, cell 4, cell 5)), cell 6)
            rawSqlProcessRow (map PersistInt64 [1 .. 6]) `shouldBe` Right expected
        it "keeps an all-null prefix separate from the next value" $ do
            let
                missing = Nothing :: Maybe (Single Int, Single Int)
            rawSqlProcessRow [PersistNull, PersistNull, PersistInt64 3]
                `shouldBe` Right (missing, Single (3 :: Int))
        let
            expectFailure row =
                case rawSqlProcessRow row :: Either T.Text ((Single Int, Single Int), Single Int) of
                    Left _ -> pure ()
                    Right result -> expectationFailure ("Unexpected successful decode of " <> show result)
        it "rejects short and long nested rows" $ do
            expectFailure (map PersistInt64 [1, 2])
            expectFailure (map PersistInt64 [1 .. 4])
        it "leaves later fields unevaluated when the first field fails" $
            expectFailure [PersistNull, error "later field", PersistInt64 3]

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
        it "leaves unterminated nested comments for the server to diagnose" $ do
            let
                prefix = "SELECT ? " <> T.replicate 32 "/* "
            escapePostgresqlPlaceholders (prefix <> "?") `shouldBe` (prefix <> "??")
