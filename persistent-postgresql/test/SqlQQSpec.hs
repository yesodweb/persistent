{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module SqlQQSpec (spec) where

import Data.Acquire (with)
import qualified Data.Conduit as C
import qualified Data.Conduit.List as CL
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Text as T
import qualified PersistentTestModels as Models
import PgInit
import Test.Hspec (runIO)

spec :: Spec
spec = do
    describe "rawSql PostgreSQL placeholders" $ do
        it "recognizes non-ASCII dollar quote tags" $ runConnAssert $ do
            ret <- rawSql "SELECT $€$who's asking?$€$, ?::int" [PersistInt64 7]
            ret @== [(Single ("who's asking?" :: T.Text), Single (7 :: Int))]
        it "binds a parameter after a continued escape string" $ runConnAssert $ do
            ret <- rawSql "SELECT E'it'\n'\\'s?', ?::int" [PersistInt64 7]
            ret @== [(Single ("it's?" :: T.Text), Single (7 :: Int))]
        it "selects an entity after a continued escape string" $ runConnAssert $ do
            person <- insertEntity $ Models.Person "Zacarias" 93 Nothing
            table <- getTableName (entityVal person)
            ret <- rawSql ("SELECT E'it' -- ?\n '\\'s', ?? FROM " <> table) []
            ret @== [(Single ("it's" :: T.Text), person)]
        it "distinguishes ordinary strings from explicit escape strings" $ runConnAssert $ do
            rawExecute "SET LOCAL standard_conforming_strings = on" []
            person <- insertEntity $ Models.Person "Zacarias" 93 Nothing
            table <- getTableName (entityVal person)
            ret <-
                rawSql ("SELECT 'a\\', E'it\\'s?', ?::int, ?? FROM " <> table) [PersistInt64 7]
            ret
                @== [
                        ( Single ("a\\" :: T.Text)
                        , Single ("it's?" :: T.Text)
                        , Single (7 :: Int)
                        , person
                        )
                    ]

        -- PostgreSQL 19 and later require standard_conforming_strings = on.
        supportsLegacyStrings <- runIO $ runConn_ $ do
            [Single version] <-
                rawSql "SELECT current_setting('server_version_num')::int" []
            pure $ (version :: Int) < 190000
        when supportsLegacyStrings $ describe "legacy strings" legacyStringSpec
    describe "sqlQQ" sqlQQSpec

legacyStringSpec :: Spec
legacyStringSpec = do
    it "renders queryResQQ using the mode at acquisition" $ runConnAssert $ do
        let
            n = 4 :: Int
        rawExecute "SET LOCAL standard_conforming_strings = on" []
        result <-
            [queryResQQ| SELECT 'a\\' -- ', '{}'::jsonb ? 'x' -- end
                               , #{n} |]
        firstRows <- liftIO $ with result $ \source -> C.runConduit $ source C..| CL.consume
        firstRows @== [[PersistText "a\\", PersistInt64 4]]
        rawExecute "SET LOCAL standard_conforming_strings = off" []
        rows <- liftIO $ with result $ \source -> C.runConduit $ source C..| CL.consume
        rows @== [[PersistText "a' -- ", PersistBool False, PersistInt64 4]]
    it "respects standard_conforming_strings for entities and values" $ runConnAssert $ do
        person <- insertEntity $ Models.Person "Zacarias" 93 Nothing
        table <- getTableName (entityVal person)
        rawExecute "SET LOCAL standard_conforming_strings = off" []
        ret <- rawSql ("SELECT 'it\\'s?', ?::int, ?? FROM " <> table) [PersistInt64 7]
        ret @== [(Single ("it's?" :: T.Text), Single (7 :: Int), person)]
        rows <- [sqlQQ| SELECT 'it\\'s?', ?? FROM ^{Models.Person} |]
        rows @== [(Single ("it's?" :: T.Text), person)]
    it "rechecks the mode for a cached statement" $ runConnAssert $ do
        -- The first -- starts a comment only when the backslash is literal.
        let
            sql = "SELECT 'a\\' -- ', ?::int -- end\n, ?::int"
        -- Switch back to each mode after its encoded query has been cached.
        forM_ [7, 8, 9] $ \n -> do
            rawExecute "SET LOCAL standard_conforming_strings = on" []
            firstRows <- rawSql sql [PersistInt64 n]
            firstRows @== [(Single ("a\\" :: T.Text), Single n)]
            rawExecute "SET LOCAL standard_conforming_strings = off" []
            secondRows <- rawSql sql [PersistInt64 3, PersistInt64 n]
            secondRows
                @== [(Single ("a' -- " :: T.Text), Single (3 :: Int), Single n)]
    it "protects a literal question mark in rawExecute" $ runConnAssert $ do
        rawExecute "SET LOCAL standard_conforming_strings = off" []
        rawExecute "SET LOCAL application_name = 'it\\'s?'" []
        result <- rawSql "SHOW application_name" []
        result @== [Single ("it's?" :: T.Text)]

sqlQQSpec :: Spec
sqlQQSpec = do
    it "binds values in order around a JSON operator, rows and a list" $ runConnAssert $ do
        let
            ids = (2 :: Int) :| [1]
            other = T.pack "café\\notes"
        forM_ ["Ada", "O'Neil?", "#{name}", ""] $ \name -> do
            let
                rows = (1 :: Int, name) :| [(2, other)]
            result <-
                [sqlQQ|
                    SELECT label, #{name}::text, '["Ada"]'::jsonb ? #{name}
                    FROM (VALUES *{rows}) AS people(i, label)
                    WHERE i IN %{ids} ORDER BY i
                |]
            result
                @== map (\n -> (Single n, Single name, Single (name == "Ada"))) [name, other]
    it "keeps explicitly trusted literal handling in the driver" $ runConnAssert $ do
        let
            expression = PersistLiteral_ Unescaped "1 + 2"
            legacy = PersistLiteral_ DbSpecific "3 + 4"
        result <- [sqlQQ| SELECT #{expression}, #{legacy}::text |]
        result @== [(Single (3 :: Int), Single (T.pack "3 + 4"))]
    it "keeps question marks in string literals" $ runConnAssert $ do
        ret <- [sqlQQ| SELECT 'hello world?' |]
        ret @== [Single (T.pack "hello world?")]
    it "keeps JSON operators separate from value splices" $ runConnAssert $ do
        let
            key = T.pack "who?"
        ret <-
            [sqlQQ|
                SELECT '{"who?": true}'::jsonb ? #{key},
                       '{"who?": true}'::jsonb ?| ARRAY[#{key}, 'other'],
                       '{"who?": true}'::jsonb ?& ARRAY[#{key}, 'other']
            |]
        ret @== [(Single True, Single True, Single False)]
    it "keeps an operator adjacent to both value splices" $ runConnAssert $ do
        let
            doc = T.pack "{\"who?\": true}"
            key = T.pack "who?"
        ret <- [sqlQQ| SELECT #{doc}?#{key} |]
        ret @== [Single True]
    it "keeps a JSON operator before an entity selection" $ runConnAssert $ do
        let
            key = T.pack "who?"
        person <- insertEntity $ Models.Person key 42 Nothing
        ret <-
            [sqlQQ|
                SELECT '{"who?": true}'::jsonb ? #{key}, ??
                FROM ^{Models.Person}
                WHERE @{Models.PersonName} = #{key}
            |]
        ret @== [(Single True, person)]
    it "distinguishes quoted ??, an entity splice and a JSON operator" $ runConnAssert $ do
        let
            name = T.pack "who?"
        person <- insertEntity $ Models.Person name 42 Nothing
        ret <-
            [sqlQQ|
                SELECT 'who??', ?? FROM ^{Models.Person}
                WHERE '{"who?": true}'::jsonb ?? #{name}
            |]
        ret @== [(Single name, person)]
    it "supports an operator with no parameters" $ runConnAssert $ do
        ret <- [sqlQQ| SELECT '["?"]'::jsonb ? '?' |]
        ret @== [Single True]

    it "uses operators with row and list splices in executeQQ and executeCountQQ" $ runConnAssert $ do
        let
            names = T.pack "who?" :| [T.pack "other"]
            rows = fmap (\name -> (name, 42 :: Int)) names
        [executeQQ|
            INSERT INTO ^{Models.Person} (@{Models.PersonName}, @{Models.PersonAge})
            SELECT name, age FROM (VALUES *{rows}) AS people(name, age)
            WHERE '{"who?": true}'::jsonb ? name
        |]
        deleted <-
            [executeCountQQ|
                DELETE FROM ^{Models.Person}
                WHERE @{Models.PersonName} IN %{names}
                  AND '{"who?": true}'::jsonb ? @{Models.PersonName}
            |]
        deleted @== 1

    it "handles operators in queryQQ and queryResQQ" $ runConnAssert $ do
        let
            key = T.pack "who?"
        rows <-
            C.runConduit $
                [queryQQ| SELECT '{"who?": true}'::jsonb ? #{key} |] C..| CL.consume
        rows @== [[PersistBool True]]
        result <- [queryResQQ| SELECT '{"who?": true}'::jsonb ? #{key} |]
        rows' <- liftIO $ with result $ \source -> C.runConduit $ source C..| CL.consume
        rows' @== [[PersistBool True]]
