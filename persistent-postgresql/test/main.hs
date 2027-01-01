{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

import PgInit

import Data.Aeson
import qualified Data.ByteString as BS
import Data.Fixed
import Data.IntMap (IntMap)
import qualified Data.Text as T
import Data.Time
import Database.Persist.Sql.Types.Internal
    ( InsertSqlResult (..)
    , SqlBackend (connInsertManySql, connInsertSql)
    , SqlBackendHooks (..)
    )
import Test.QuickCheck

import qualified ArrayAggTest
import qualified CompositeTest
import qualified CustomConstraintTest
import qualified CustomPersistFieldTest
import qualified CustomPrimaryKeyReferenceTest
import qualified DataTypeTest
import qualified EmbedOrderTest
import qualified EmbedTest
import qualified EmptyEntityTest
import qualified EquivalentTypeTestPostgres
import qualified ForeignKey
import qualified GeneratedColumnTestSQL
import qualified HtmlTest
import qualified ImplicitUuidSpec
import qualified JSONTest
import qualified LargeNumberTest
import qualified LongIdentifierTest
import qualified MaxLenTest
import qualified MaybeFieldDefsTest
import qualified MigrationColumnLengthTest
import qualified MigrationOnlyTest
import qualified MigrationReferenceSpec
import qualified MigrationSpec
import qualified MigrationTest
import qualified MpsCustomPrefixTest
import qualified MpsNoPrefixTest
import qualified PersistUniqueTest
import qualified PersistentTest
import qualified PersistentTestModels as Models
import qualified PgIntervalTest
import qualified PrimaryTest
import qualified RawSqlTest
import qualified ReadWriteTest
import qualified Recursive
import qualified RenameTest
import qualified ResultErrorSpec
import qualified SumTypeTest
import qualified TransactionLevelTest
import qualified TreeTest
import qualified TypeLitFieldDefsTest
import qualified UniqueTest
import qualified UpsertTest
import qualified UpsertWhere

type Tuple = (,)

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
    jsonb Value
|]

share
    [mkPersist sqlSettings, mkMigrate "generatedPrimaryMigration"]
    [persistLowerCase|
GeneratedPrimary
    computed Int generated="source + 1"
    source Int
    Primary computed
    deriving Eq Show
|]

instance Arbitrary DataTypeTable where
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
            <*> (arbitrary) -- utc
            <*> (truncateUTCTime =<< arbitrary) -- utc
            <*> fmap getValue arbitrary -- value

setup :: (MonadIO m) => Migration -> ReaderT SqlBackend m ()
setup migration = do
    printMigration migration
    runMigrationUnsafe migration

main :: IO ()
main = do
    runConn $ do
        mapM_
            setup
            [ PersistentTest.testMigrate
            , PersistentTest.noPrefixMigrate
            , PersistentTest.customPrefixMigrate
            , PersistentTest.treeMigrate
            , EmbedTest.embedMigrate
            , EmbedOrderTest.embedOrderMigrate
            , LargeNumberTest.numberMigrate
            , UniqueTest.uniqueMigrate
            , MaxLenTest.maxlenMigrate
            , MaybeFieldDefsTest.maybeFieldDefMigrate
            , TypeLitFieldDefsTest.typeLitFieldDefsMigrate
            , Recursive.recursiveMigrate
            , CompositeTest.compositeMigrate
            , TreeTest.treeMigrate
            , PersistUniqueTest.migration
            , RenameTest.migration
            , CustomPersistFieldTest.customFieldMigrate
            , PrimaryTest.migration
            , CustomPrimaryKeyReferenceTest.migration
            , MigrationColumnLengthTest.migration
            , TransactionLevelTest.migration
            , LongIdentifierTest.migration
            , ForeignKey.compositeMigrate
            , MigrationTest.migrationMigrate
            , PgIntervalTest.pgIntervalMigrate
            , UpsertWhere.upsertWhereMigrate
            , ImplicitUuidSpec.implicitUuidMigrate
            ]
        PersistentTest.cleanDB
        ForeignKey.cleanDB

    hspec $ do
        ImplicitUuidSpec.spec
        MigrationReferenceSpec.spec
        MigrationSpec.spec
        RenameTest.specsWith runConnAssert
        DataTypeTest.specsWith
            runConnAssert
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
            , TestFn "time" (DataTypeTest.roundTime . dataTypeTableTime)
            , TestFn "utc" (DataTypeTest.roundUTCTime . dataTypeTableUtc)
            , TestFn "jsonb" dataTypeTableJsonb
            ]
            [("pico", dataTypeTablePico)]
            dataTypeTableDouble
        HtmlTest.specsWith
            runConnAssert
            (Just (runMigrationSilent HtmlTest.htmlMigrate))

        EmbedTest.specsWith runConnAssert
        EmbedOrderTest.specsWith runConnAssert
        LargeNumberTest.specsWith runConnAssert
        ForeignKey.specsWith runConnAssert
        UniqueTest.specsWith runConnAssert
        MaxLenTest.specsWith runConnAssert
        MaybeFieldDefsTest.specsWith runConnAssert
        TypeLitFieldDefsTest.specsWith runConnAssert
        Recursive.specsWith runConnAssert
        SumTypeTest.specsWith
            runConnAssert
            (Just (runMigrationSilent SumTypeTest.sumTypeMigrate))
        MigrationTest.specsWith runConnAssert
        MigrationOnlyTest.specsWith
            runConnAssert
            ( Just $
                runMigrationSilent MigrationOnlyTest.migrateAll1
                    >> runMigrationSilent MigrationOnlyTest.migrateAll2
            )
        PersistentTest.specsWith runConnAssert
        ReadWriteTest.specsWith runConnAssert
        PersistentTest.filterOrSpecs runConnAssert
        RawSqlTest.specsWith runConnAssert
        describe "sqlQQ" $ do
            it "keeps question marks in string literals" $ runConnAssert $ do
                ret <- [sqlQQ| SELECT 'hello world?' |]
                ret @== [Single (T.pack "hello world?")]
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
        UpsertTest.specsWith
            runConnAssert
            UpsertTest.Don'tUpdateNull
            UpsertTest.UpsertPreserveOldKey

        MpsNoPrefixTest.specsWith runConnAssert
        MpsCustomPrefixTest.specsWith runConnAssert
        EmptyEntityTest.specsWith
            runConnAssert
            (Just (runMigrationSilent EmptyEntityTest.migration))
        CompositeTest.specsWith runConnAssert
        TreeTest.specsWith runConnAssert
        PersistUniqueTest.specsWith runConnAssert
        PrimaryTest.specsWith runConnAssert
        it "does not request the generated key for insert_" $ runConnAssert $ do
            _ <- runMigrationSilent generatedPrimaryMigration
            let
                insertOnly = SqlBackendHooks $ \_ sql stmt -> do
                    assertBool (T.unpack sql) $ not $ T.pack "RETURNING" `T.isInfixOf` T.toUpper sql
                    pure stmt
            local (setConnHooks insertOnly) $ do
                insert_ (GeneratedPrimary 0 1)
                withReaderT SqlWriteBackend $ insert_ (GeneratedPrimary 0 2)
        it "keeps the single-row statement when an adapter supplies a generated key" $ runConnAssert $ do
            _ <- runMigrationSilent generatedPrimaryMigration
            let
                routed conn =
                    conn
                        { connInsertSql = \_ inputs ->
                            ISRManyKeys
                                "INSERT INTO generated_primary(source) VALUES (?)"
                                (PersistInt64 51 : inputs)
                        , connInsertManySql = Just $ \_ _ -> error "unexpected bulk insert"
                        }
            key <- local routed $ insert (GeneratedPrimary 0 50)
            key @== GeneratedPrimaryKey 51
            get key >>= (@== Just (GeneratedPrimary 51 50))
        it "returns the generated natural key even when the input matches another key" $ runConnAssert $ do
            _ <- runMigrationSilent generatedPrimaryMigration
            insert_ (GeneratedPrimary 0 40)
            row <- insertEntity (GeneratedPrimary 41 41)
            row @== Entity (GeneratedPrimaryKey 42) (GeneratedPrimary 42 41)
        CustomPersistFieldTest.specsWith runConnAssert
        CustomPrimaryKeyReferenceTest.specsWith runConnAssert
        MigrationColumnLengthTest.specsWith runConnAssert
        EquivalentTypeTestPostgres.specs
        TransactionLevelTest.specsWith runConnAssert
        LongIdentifierTest.specsWith runConnAssertUseConf -- Have at least one test use the conf variant of connecting to Postgres, to improve test coverage.
        JSONTest.specs
        CustomConstraintTest.specs
        UpsertWhere.specs
        PgIntervalTest.specs
        ArrayAggTest.specs
        ResultErrorSpec.spec
        GeneratedColumnTestSQL.specsWith runConnAssert
