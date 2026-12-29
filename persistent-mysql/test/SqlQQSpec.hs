{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module SqlQQSpec (spec) where

import Data.Acquire (with)
import qualified Data.ByteString as BS
import qualified Data.Conduit as C
import qualified Data.Conduit.List as CL
import Data.List.NonEmpty (NonEmpty (..))
import MyInit
import qualified PersistentTestModels as Models

spec :: Spec
spec = do
    describe "rawSql MySQL placeholders" $ do
        it "does not change ROW_COUNT() while locating placeholders" $ db $ do
            let
                person = Models.Person "Zacarias" 93 Nothing :: Models.Person
            insert_ person
            table <- getTableName person
            age <- getFieldName Models.PersonAge
            rawExecute ("/* sql_mode */ UPDATE " <> table <> " SET " <> age <> " = 42") []
            ret <- rawSql "SELECT ROW_COUNT(), 'it\\'s?', ?" [PersistInt64 7]
            ret @== [(Single (1 :: Int), Single ("it's?" :: Text), Single (7 :: Int))]
        it "preserves ROW_COUNT() for both matching and empty prepared writes" $ db $ do
            let
                person = Models.Person "Zacarias" 93 Nothing :: Models.Person
            insert_ person
            table <- getTableName person
            rawExecute
                ( "PREPARE delete_person FROM 'DELETE FROM "
                    <> table
                    <> " WHERE id = LAST_INSERT_ID()'"
                )
                []
            rawExecute "EXECUTE delete_person" []
            firstRows <- rawSql "SELECT ROW_COUNT()" []
            firstRows @== [Single (1 :: Int)]
            rawExecute "EXECUTE delete_person" []
            secondRows <- rawSql "SELECT ROW_COUNT()" []
            secondRows @== [Single (0 :: Int)]
            rawExecute "DEALLOCATE PREPARE delete_person" []
        it "selects an entity after backslash-escaped quotes" $ db $ do
            person <- insertEntity $ Models.Person "Zacarias" 93 Nothing
            table <- getTableName (entityVal person)
            ret <- rawSql ("SELECT 'it\\'s?', \"a\\\"b\", ?? FROM " <> table) []
            ret @== [(Single ("it's?" :: Text), Single ("a\"b" :: Text), person)]
        it "distinguishes subtraction, hash comments and non-nested comments" $ db $ do
            person <- insertEntity $ Models.Person "Zacarias" 93 Nothing
            table <- getTableName (entityVal person)
            ret <-
                rawSql
                    ("SELECT 1--2, # user's ??\n /* a /* b */ ?? FROM " <> table)
                    []
            ret @== [(Single (3 :: Int), person)]
        it "respects NO_BACKSLASH_ESCAPES for entities and values" $ db $ do
            person <- insertEntity $ Models.Person "Zacarias" 93 Nothing
            table <- getTableName (entityVal person)
            rawExecute "SET SESSION sql_mode = 'NO_BACKSLASH_ESCAPES'" []
            ret <- rawSql ("SELECT 'a\\', ?, ?? FROM " <> table) [PersistInt64 7]
            ret @== [(Single ("a\\" :: Text), Single (7 :: Int), person)]
            rows <-
                [sqlQQ| SELECT 'a\\' AS @{Models.PersonName}, ?? FROM ^{Models.Person} |]
            rows @== [(Single ("a\\" :: Text), person)]
        it "binds rawExecute parameters under NO_BACKSLASH_ESCAPES" $ db $ do
            rawExecute
                "PREPARE change_mode FROM 'SET SESSION sql_mode = ''NO_BACKSLASH_ESCAPES'''"
                []
            rawExecute "EXECUTE change_mode" []
            rawExecute "SET @label = 'a\\', @n = ?" [PersistInt64 7]
            result <- rawSql "SELECT @label, @n" []
            result @== [(Single ("a\\" :: Text), Single (7 :: Int))]
            rawExecute "DEALLOCATE PREPARE change_mode" []
        it "treats double quotes as identifiers under ANSI_QUOTES" $ db $ do
            person <- insertEntity $ Models.Person "Zacarias" 93 Nothing
            table <- getTableName (entityVal person)
            rawExecute "/* session */ SET @@session.sql_mode = 'ANSI_QUOTES'" []
            ret <- rawSql ("SELECT 1 AS \"a\\\", ?, ?? FROM " <> table) [PersistInt64 7]
            ret @== [(Single (1 :: Int), Single (7 :: Int), person)]
        it "rechecks the mode for a cached statement" $ db $ do
            -- The first -- starts a comment only when the backslash is literal.
            let
                sql = "SELECT 'a\\' -- ', ? -- end\n, ?"
            firstRows <- rawSql sql [PersistInt64 3, PersistInt64 7]
            firstRows
                @== [(Single ("a' -- " :: Text), Single (3 :: Int), Single (7 :: Int))]
            rawExecute "SET SESSION sql_mode = 'NO_BACKSLASH_ESCAPES'" []
            secondRows <- rawSql sql [PersistInt64 7]
            secondRows @== [(Single ("a\\" :: Text), Single (7 :: Int))]

    describe "MySQL executable comments" $ do
        it "returns a handwritten question mark inside an executable comment" $ db $ do
            let
                number = 3 :: Int
            ret <- [sqlQQ| SELECT /*! ?, */ #{number} |]
            ret @== [(Single ("?" :: Text), Single number)]
        it "binds splices inside executable comments" $ db $ do
            let
                a = 3 :: Int
                b = 4 :: Int
            ret <- [sqlQQ| SELECT 1 /*! + #{a} */ + #{b} |]
            ret @== [Single (8 :: Int)]
        it "keeps text values inside a version guard even when the server skips it" $ db $ do
            let
                value = "é*/who's asking?" :: Text
                n = 7 :: Int
            ret <- [sqlQQ| SELECT /*!999999 #{value}, */ #{n} |]
            ret @== [Single n]
        it "expands only unquoted entity markers inside executable comments" $ db $ do
            person <- insertEntity $ Models.Person "Ada" 42 Nothing
            ret <- [sqlQQ| SELECT /*! '??', ?? */ FROM ^{Models.Person} |]
            ret @== [(Single ("??" :: Text), person)]
        it "binds rawSql parameters inside versioned comments" $ db $ do
            ret <- rawSql "SELECT 1 /*!50100 + ? */ + ?" [PersistInt64 3, PersistInt64 4]
            ret @== [Single (8 :: Int)]
        it "tracks a conditional SET after a leading comment" $ db $ do
            rawExecute
                "/* app */ /*!50100 SET SESSION sql_mode = 'NO_BACKSLASH_ESCAPES' */"
                []
            ret <- rawSql "SELECT 'x\\', ?" [PersistInt64 7]
            ret @== [(Single ("x\\" :: Text), Single (7 :: Int))]

    describe "MySQL session diagnostics" $ do
        it "leaves duplicate-key warnings available after a zero-row EXECUTE" $ db $ do
            rawExecute "CREATE TEMPORARY TABLE qq_warnings (i INT PRIMARY KEY)" []
            rawExecute "INSERT INTO qq_warnings VALUES (1)" []
            rawExecute "PREPARE add_row FROM 'INSERT IGNORE INTO qq_warnings VALUES (1)'" []
            affected <- rawExecuteCount "EXECUTE add_row" []
            warnings <- rawSql "SHOW WARNINGS" []
            rawExecute "DEALLOCATE PREPARE add_row" []
            affected @== 0
            warningCodes warnings @== [1062]
        it "keeps warnings when a comment mentions EXECUTE" $ db $ do
            let
                sql = "SET @orig_value = CAST('quota' AS SIGNED)"
            rawExecute sql []
            ordinary <- rawSql "SHOW WARNINGS" []
            rawExecute ("/* execute */ " <> sql) []
            tagged <- rawSql "SHOW WARNINGS" []
            warningCodes ordinary @== [1292]
            warningCodes tagged @== warningCodes ordinary
        it "preserves diagnostics from a SET that changes sql_mode" $ db $ do
            rawExecute
                "SET @n = CAST('quota' AS SIGNED), SESSION sql_mode = 'NO_BACKSLASH_ESCAPES'"
                []
            rawExecute "GET DIAGNOSTICS @num = NUMBER" []
            totals <- rawSql "/* app */ SHOW COUNT(*) WARNINGS" []
            totals @== [Single (1 :: Int)]
            warnings <- rawSql "SHOW WARNINGS" []
            warningCodes warnings @== [1292]
            ret <- rawSql "SELECT @num, 'x\\', ?" [PersistInt64 7]
            ret @== [(Single (1 :: Int), Single ("x\\" :: Text), Single (7 :: Int))]
        it "ignores escaped quotes in comments on diagnostic queries" $ db $ do
            rawExecute "PREPARE warn FROM 'SET @a = CAST(''quota'' AS SIGNED)'" []
            rawExecute "EXECUTE warn" []
            direct <- rawSql "/* who\\'s asking? */ SHOW WARNINGS" []
            warningCodes direct @== [1292]
            quoted <- [sqlQQ| /* who\\'s asking? */ SHOW WARNINGS |]
            warningCodes quoted @== [1292]
            rawExecute "DEALLOCATE PREPARE warn" []
        it "preserves the warning count with quoted system variable names" $ db $ do
            rawExecute "PREPARE warn FROM 'SET @a = CAST(''quota'' AS SIGNED)'" []
            rawExecute "EXECUTE warn" []
            direct <- rawSql "SELECT @@`WARNING_COUNT`" []
            direct @== [Single (1 :: Int)]
            rawExecute "EXECUTE warn" []
            quoted <- [sqlQQ| SELECT @@session.`warning_count`, ? |]
            quoted @== [(Single (1 :: Int), Single ("?" :: Text))]
            rawExecute "DEALLOCATE PREPARE warn" []
        it "preserves row counts in a parameterized query after a mode change" $ db $ do
            rawExecute "SET SESSION sql_mode = 'NO_BACKSLASH_ESCAPES'" []
            ret <- rawSql "SELECT ROW_COUNT(), 'x\\', ?" [PersistInt64 7]
            ret @== [(Single (0 :: Int), Single ("x\\" :: Text), Single (7 :: Int))]
        it "preserves FOUND_ROWS() from a result preceding SET" $ db $ do
            rows <- rawSql "SELECT 1 UNION ALL SELECT 2" []
            rows @== [Single (1 :: Int), Single 2]
            rawExecute "SET SESSION sql_mode = 'NO_BACKSLASH_ESCAPES'" []
            result <- [sqlQQ| SELECT FOUND_ROWS(), ? |]
            result @== [(Single (2 :: Int), Single ("?" :: Text))]
        it "preserves ROW_COUNT() after a write that reads a warning count" $ db $ do
            rawExecute "CREATE TEMPORARY TABLE qq_diagnostics (n INT)" []
            rawExecute "SET @n = CAST('quota' AS SIGNED), SESSION sql_mode = ''" []
            rawExecute "INSERT INTO qq_diagnostics VALUES (@@warning_count), (42)" []
            affected <- rawSql "SELECT ROW_COUNT()" []
            affected @== [Single (2 :: Int)]
            rows <- rawSql "SELECT n FROM qq_diagnostics ORDER BY n" []
            rows @== [Single (1 :: Int), Single 42]
        it "does not overwrite counts from later statements when refreshing sql_mode" $ db $ do
            rawExecute "CREATE TEMPORARY TABLE qq_counts (n INT)" []
            rawExecute "SET SESSION sql_mode = 'NO_BACKSLASH_ESCAPES'" []
            rawExecute "/* @@warning_count */ INSERT INTO qq_counts VALUES (1), (2)" []
            ret <- rawSql "SELECT ROW_COUNT(), 'x\\', ?" [PersistInt64 7]
            ret @== [(Single (2 :: Int), Single ("x\\" :: Text), Single (7 :: Int))]
            rawExecute "SET SESSION sql_mode = ''" []
            rows <- rawSql "SELECT n FROM qq_counts ORDER BY n" []
            rows @== [Single (1 :: Int), Single 2]
            result <- rawSql "SELECT FOUND_ROWS(), ?" [PersistText "who?"]
            result @== [(Single (2 :: Int), Single ("who?" :: Text))]
        it "allows parameters in the diagnostic query after EXECUTE" $ db $ do
            rawExecute "PREPARE warn FROM 'SET @a = CAST(''quota'' AS SIGNED)'" []
            rawExecute "EXECUTE warn" []
            warnings <- rawSql "SHOW WARNINGS LIMIT ?" [PersistInt64 1]
            rawExecute "DEALLOCATE PREPARE warn" []
            warningCodes warnings @== [1292]

    describe "MySQL quasiquoters" $ do
        it "keeps value order when reusing statements across quoting modes" $ db $ do
            rawExecute "CREATE TEMPORARY TABLE qq_labels (i INT, label TEXT)" []
            let
                ids = (2 :: Int) :| [1]
                modes =
                    ["", "NO_BACKSLASH_ESCAPES", "NO_BACKSLASH_ESCAPES,ANSI_QUOTES", "ANSI_QUOTES"]
            forM_ modes $ \mode -> do
                rawExecute "SET SESSION sql_mode = ?" [PersistText mode]
                let
                    name = "O'Neil?" <> mode
                    other = "café\\notes" :: Text
                    rows = (1 :: Int, name) :| [(2, other)]
                [executeQQ| INSERT INTO qq_labels VALUES *{rows} |]
                result <-
                    [sqlQQ| SELECT ?, label, #{name} FROM qq_labels WHERE i IN %{ids} ORDER BY i |]
                result
                    @== map (\n -> (Single ("?" :: Text), Single n, Single name)) [name, other]
                deleted <- [executeCountQQ| DELETE FROM qq_labels WHERE i IN %{ids} |]
                deleted @== 2
        it "keeps explicitly trusted literal handling in the driver" $ db $ do
            let
                expression = PersistLiteral_ Unescaped "1 + 2"
                legacy = PersistLiteral_ DbSpecific "3 + 4"
            result <- [sqlQQ| SELECT #{expression}, #{legacy} |]
            result @== [(Single (3 :: Int), Single (7 :: Int))]
        it "keeps operators separate across a splice when locating escaped quotes" $ db $ do
            rawExecute "SET SESSION sql_mode = 'NO_BACKSLASH_ESCAPES'" []
            rows <- [sqlQQ| SELECT -#{3 :: Int}- 1, 'x\\', ? |]
            rows @== [(Single (-4 :: Int), Single ("x\\" :: Text), Single ("?" :: Text))]
        it "binds text and binary values under NO_BACKSLASH_ESCAPES" $ db $ do
            let
                value = "who's asking?\\café\0" :: Text
                bytes = BS.pack [0, 39, 63, 92, 255]
            rawExecute "SET SESSION sql_mode = 'NO_BACKSLASH_ESCAPES'" []
            result <- [sqlQQ| SELECT ?, #{value}, #{bytes} |]
            result @== [(Single ("?" :: Text), Single value, Single bytes)]
            [executeQQ| SET @label = #{value} |]
            stored <- rawSql "SELECT @label" []
            stored @== [Single value]
        it "renders queryResQQ using the mode at acquisition" $ db $ do
            let
                n = 4 :: Int
            rawExecute "SET SESSION sql_mode = 'NO_BACKSLASH_ESCAPES'" []
            result <-
                [queryResQQ| SELECT 'a\\' -- ', ? -- end
                                   , #{n} |]
            firstRows <- liftIO $ with result $ \source -> C.runConduit $ source C..| CL.consume
            firstRows @== [[PersistText "a\\", PersistInt64 4]]
            rawExecute "SET SESSION sql_mode = ''" []
            rows <- liftIO $ with result $ \source -> C.runConduit $ source C..| CL.consume
            rows @== [[PersistText "a' -- ", PersistText "?", PersistInt64 4]]
        it "sqlQQ keeps handwritten question marks separate from bound values" $ db $ do
            let
                value = "bound" :: Text
            ret <- [sqlQQ| SELECT ?, #{value}, 'who??' |]
            ret @== [(Single ("?" :: Text), Single value, Single ("who??" :: Text))]
        it "sqlQQ preserves question marks in MySQL comments and quoted names" $ db $ do
            let
                firstValue = "what's this?" :: Text
                secondValue = "another?" :: Text
            ret <-
                [sqlQQ|
                    SELECT `who?`, #{firstValue} AS "what?" -- ?
                    FROM (SELECT /* don't bind ? */ #{secondValue} AS `who?`) AS t
                |]
            ret @== [(Single secondValue, Single firstValue)]
        it "executeQQ ignores question marks in MySQL comments" $ db $ do
            let
                value = 1 :: Int
            [executeQQ| DO /* ? */ #{value} # ? |]
        it "rawSql still binds positional parameters around MySQL comments" $ db $ do
            ret <- rawSql "SELECT ?--1, /* ? */ ? # ?" [PersistInt64 1, PersistInt64 3]
            ret @== [(Single (2 :: Int), Single (3 :: Int))]

warningCodes :: [(Single Text, Single Int, Single Text)] -> [Int]
warningCodes = map (\(_, Single code, _) -> code)
