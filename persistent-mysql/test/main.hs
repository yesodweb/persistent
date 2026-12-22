{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

import MyInit

import qualified Data.ByteString as BS
import Data.Fixed
import Data.Int (Int8)
import Data.IntMap (IntMap)
import qualified Data.Text as T
import Data.Time
    ( Day
    , TimeOfDay (..)
    , UTCTime (..)
    , timeOfDayToTime
    , timeToTimeOfDay
    )
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Database.Persist.Sql
import Test.QuickCheck

import qualified CompositeTest
import qualified CustomPersistFieldTest
import qualified CustomPrimaryKeyReferenceTest
import qualified DataTypeTest
import qualified EmbedOrderTest
import qualified EmbedTest
import qualified EmptyEntityTest
import qualified EquivalentTypeTest
import qualified HtmlTest
import qualified InsertDuplicateUpdate
import qualified LargeNumberTest
import qualified MaxLenTest
import qualified MaybeFieldDefsTest
import qualified MigrationColumnLengthTest
import qualified MigrationIdempotencyTest
import qualified MigrationOnlyTest
import qualified MigrationTest
import qualified MpsCustomPrefixTest
import qualified MpsNoPrefixTest
import qualified PersistUniqueTest
import qualified PersistentTest
import qualified PersistentTestModels as Models
import qualified TypeLitFieldDefsTest

-- FIXME: Not used... should it be?
-- import qualified PrimaryTest
import qualified RawSqlTest
import qualified ReadWriteTest
import qualified Recursive

-- TODO: can't use this as MySQL can't do DEFAULT CURRENT_DATE
import qualified CustomConstraintTest
import qualified ForeignKey
import qualified GeneratedColumnTestSQL
import qualified ImplicitUuidSpec
import qualified JSONTest
import qualified LongIdentifierTest
import qualified RenameTest
import qualified SumTypeTest
import qualified TransactionLevelTest
import qualified UniqueTest
import qualified UpsertTest

type Tuple a b = (a, b)

-- Test lower case names
share
    [mkPersist persistSettings, mkMigrate "dataTypeMigrate"]
    [persistLowerCase|
DataTypeTable no-json
    text Text
    textMaxLen Text maxlen=100
    bytes ByteString
    bytesTextTuple (Tuple ByteString Text)
    bytesMaxLen ByteString maxlen=100
    int Int
    intList [Int]
    intMap (IntMap Int)
    double Double
    bool Bool
    day Day
    pico Pico
    time TimeOfDay
    utc UTCTime
    -- For MySQL, provide extra tests for time fields with fractional seconds,
    -- since the default (used above) is to have no fractional part.  This
    -- requires the server version to be at least 5.6.4, and should be switched
    -- off for older servers by defining OLD_MYSQL.
    timeFrac TimeOfDay sqltype=TIME(6)
    utcFrac UTCTime sqltype=DATETIME(6)
    tinyint Int8 sqltype=TINYINT
    tinyint4 Int8 sqltype=TINYINT(4)
|]

instance Arbitrary (DataTypeTableGeneric backend) where
    arbitrary =
        DataTypeTable
            <$> arbText -- text
            <*> (T.take 100 <$> arbText) -- textManLen
            <*> arbitrary -- bytes
            <*> liftA2 (,) arbitrary arbText -- bytesTextTuple
            <*> (BS.take 100 <$> arbitrary) -- bytesMaxLen
            <*> arbitrary -- int
            <*> arbitrary -- intList
            <*> arbitrary -- intMap
            <*> arbitrary -- double
            <*> arbitrary -- bool
            <*> arbitrary -- day
            <*> arbitrary -- pico
            <*> ((truncateTimeOfDay =<< arbitrary) `suchThat` roundsWithinDay) -- time
            <*> (truncateUTCTime =<< arbitrary) -- utc
            <*> (truncateTimeOfDay =<< arbitrary) -- timeFrac
            <*> (truncateUTCTime =<< arbitrary) -- utcFrac
            <*> arbitrary -- tinyint
            <*> choose (-8, 7) -- tinyint4

-- MySQL rounds TIME to whole seconds. The last half second of the day
-- becomes 24:00:00, a valid duration that cannot decode as a TimeOfDay.
-- TIME(6) keeps the fractional seconds, so it needs no such restriction.
roundsWithinDay :: TimeOfDay -> Bool
roundsWithinDay t = roundFn (timeOfDayToTime t) < 24 * 60 * 60

setup :: (HasCallStack, MonadUnliftIO m) => Migration -> ReaderT SqlBackend m ()
setup migration = do
    printMigration migration
    _ <- runMigrationUnsafe migration
    pure ()

main :: IO ()
main = do
    runConn $ do
        mapM_
            setup
            [ PersistentTest.testMigrate
            , PersistentTest.noPrefixMigrate
            , PersistentTest.customPrefixMigrate
            , EmbedTest.embedMigrate
            , EmbedOrderTest.embedOrderMigrate
            , LargeNumberTest.numberMigrate
            , UniqueTest.uniqueMigrate
            , MaxLenTest.maxlenMigrate
            , MaybeFieldDefsTest.maybeFieldDefMigrate
            , TypeLitFieldDefsTest.typeLitFieldDefsMigrate
            , Recursive.recursiveMigrate
            , CompositeTest.compositeMigrate
            , PersistUniqueTest.migration
            , RenameTest.migration
            , CustomPersistFieldTest.customFieldMigrate
            , InsertDuplicateUpdate.duplicateMigrate
            , MigrationIdempotencyTest.migration
            , MigrationTest.migrationMigrate
            , CustomPrimaryKeyReferenceTest.migration
            , MigrationColumnLengthTest.migration
            , TransactionLevelTest.migration
            , LongIdentifierTest.migration
            , ForeignKey.compositeMigrate
            ]
        PersistentTest.cleanDB
        ForeignKey.cleanDB

    hspec $ do
        ImplicitUuidSpec.spec
        xdescribe "This is pending on MySQL because you can't have DEFAULT CURRENT_DATE" $ do
            RenameTest.specsWith db
        DataTypeTest.specsWith
            db
            (Just (runMigrationSilent dataTypeMigrate))
            [ TestFn "text" dataTypeTableText
            , TestFn "textMaxLen" dataTypeTableTextMaxLen
            , TestFn "bytes" dataTypeTableBytes
            , TestFn "bytesTextTuple" dataTypeTableBytesTextTuple
            , TestFn "bytesMaxLen" dataTypeTableBytesMaxLen
            , TestFn "int" dataTypeTableInt
            , TestFn "intList" dataTypeTableIntList
            , TestFn "intMap" dataTypeTableIntMap
            , TestFn "bool" dataTypeTableBool
            , TestFn "day" dataTypeTableDay
            , TestFn "time" (roundTime . dataTypeTableTime)
            , TestFn "utc" (roundUTCTime . dataTypeTableUtc)
            , TestFn "timeFrac" (dataTypeTableTimeFrac)
            , TestFn "utcFrac" (dataTypeTableUtcFrac)
            , TestFn "tinyint" dataTypeTableTinyint
            , TestFn "tinyint4" dataTypeTableTinyint4
            ]
            [("pico", dataTypeTablePico)]
            dataTypeTableDouble
        it "rounds TIME to seconds and preserves microseconds in TIME(6)" $ db $ do
            let
                times =
                    [ TimeOfDay 12 0 0.5
                    , TimeOfDay 23 59 59.499999
                    , TimeOfDay 23 59 59.5
                    , TimeOfDay 23 59 59.999999
                    ]
                expected t
                    | roundsWithinDay t = T.pack (show (roundTime t))
                    | otherwise = "24:00:00"
            forM_ times $ \t -> do
                -- Read TIME as text so we can check 24:00:00 too.
                [(Single rounded, Single precise)] <-
                    rawSql
                        "SELECT CAST(CAST(? AS TIME) AS CHAR), CAST(? AS TIME(6))"
                        [toPersistValue t, toPersistValue t]
                liftIO $ do
                    rounded `shouldBe` expected t
                    precise `shouldBe` t
        HtmlTest.specsWith
            db
            (Just (runMigrationSilent HtmlTest.htmlMigrate))
        EmbedTest.specsWith db
        EmbedOrderTest.specsWith db
        LargeNumberTest.specsWith db
        UniqueTest.specsWith db
        MaybeFieldDefsTest.specsWith db
        TypeLitFieldDefsTest.specsWith db
        MaxLenTest.specsWith db
        Recursive.specsWith db
        SumTypeTest.specsWith db (Just (runMigrationSilent SumTypeTest.sumTypeMigrate))
        MigrationOnlyTest.specsWith
            db
            ( Just $ do
                void $ rawExecute "DROP TABLE IF EXISTS referencing;" []
                void $ rawExecute "DROP TABLE IF EXISTS two_field;" []
                void $ runMigrationSilent MigrationOnlyTest.migrateAll1
                void $ runMigrationSilent MigrationOnlyTest.migrateAll2
            )
        PersistentTest.specsWith db
        PersistentTest.filterOrSpecs db
        ReadWriteTest.specsWith db
        RawSqlTest.specsWith db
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
        UpsertTest.specsWith
            db
            UpsertTest.Don'tUpdateNull
            UpsertTest.UpsertPreserveOldKey

        ForeignKey.specsWith db
        MpsNoPrefixTest.specsWith db
        MpsCustomPrefixTest.specsWith db
        EmptyEntityTest.specsWith
            db
            (Just (runMigrationSilent EmptyEntityTest.migration))
        CompositeTest.specsWith db
        PersistUniqueTest.specsWith db
        CustomPersistFieldTest.specsWith db
        CustomPrimaryKeyReferenceTest.specsWith db
        InsertDuplicateUpdate.specs
        MigrationColumnLengthTest.specsWith db
        EquivalentTypeTest.specsWith db
        TransactionLevelTest.specsWith db

        MigrationIdempotencyTest.specsWith db
        MigrationTest.specsWith db
        CustomConstraintTest.specs db
        LongIdentifierTest.specsWith db
        GeneratedColumnTestSQL.specsWith db
        JSONTest.specs

-- MySQL rounds half seconds up, while Haskell's round chooses the even integer.
roundFn :: (RealFrac a) => a -> Integer
roundFn seconds = floor (seconds + 0.5)

roundTime :: TimeOfDay -> TimeOfDay
roundTime t = timeToTimeOfDay $ fromIntegral $ roundFn $ timeOfDayToTime t

roundUTCTime :: UTCTime -> UTCTime
roundUTCTime t =
    posixSecondsToUTCTime $ fromIntegral $ roundFn $ utcTimeToPOSIXSeconds t
