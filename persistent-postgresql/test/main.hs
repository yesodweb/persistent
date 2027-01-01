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

import PgInit

import qualified Data.Acquire as Acquire
import Data.Aeson
import qualified Data.ByteString as BS
import Data.Conduit (runConduit, yield, (.|))
import qualified Data.Conduit.List as CL
import Data.Fixed
import Data.IntMap (IntMap)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Time
import qualified Data.Vault.Strict as Vault
import qualified Database.Persist.Sql.Types.Internal as Sql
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
DiscardedDate
    Id Day default='infinity'
    source Int
    deriving Eq Show
DiscardedGeneratedDate
    computed Day generated="'infinity'::date"
    source Int
    Primary computed
    deriving Eq Show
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
        it "does not decode the unused date returned by insert_" $ runConnAssert $ do
            rawExecute
                "CREATE TEMP TABLE discarded_date(id date PRIMARY KEY DEFAULT 'infinity', source BIGINT)"
                []
            insert_ (DiscardedDate 42)
            count ([] :: [Filter DiscardedDate]) >>= (@== 1)
        it "does not decode a custom RETURNING for a discarded generated key" $ runConnAssert $ do
            rawExecute
                "CREATE TEMP TABLE discarded_generated_date(computed date GENERATED ALWAYS AS ('infinity'::date) STORED PRIMARY KEY, source BIGINT)"
                []
            let
                custom conn =
                    conn
                        { Sql.connInsertSql = \_ _ ->
                            Sql.ISRSingle
                                "INSERT INTO discarded_generated_date(source) VALUES (?) RETURNING computed AS discarded_key"
                        }
            local custom $ insert_ (DiscardedGeneratedDate (fromGregorian 2024 1 1) 41)
            count ([] :: [Filter DiscardedGeneratedDate]) >>= (@== 1)
        it "steps custom returning statements on both write paths" $ runConnAssert $ do
            _ <- runMigrationSilent generatedPrimaryMigration
            let
                onPull = Sql.SqlBackendHooks $ \_ _ stmt ->
                    pure
                        stmt
                            { Sql.stmtQuery = \vs -> pure $ do
                                rows <- liftIO $ Acquire.with (Sql.stmtQuery stmt vs) $ \src ->
                                    runConduit $ src .| CL.consume
                                mapM_ yield rows
                            }
                delayed backend =
                    setConnHooks
                        onPull
                        backend
                            { Sql.connInsertSql = \_ _ ->
                                Sql.ISRSingle
                                    "INSERT INTO generated_primary(source) VALUES (?) RETURNING computed AS computed_key"
                            }
            local delayed $ do
                insert_ (GeneratedPrimary 0 72)
                withReaderT SqlWriteBackend $ insert_ (GeneratedPrimary 0 73)
            get (GeneratedPrimaryKey 73) >>= (@== Just (GeneratedPrimary 73 72))
            get (GeneratedPrimaryKey 74) >>= (@== Just (GeneratedPrimary 74 73))
        it "keeps the source when a hook pulls the insert during acquisition" $ runConnAssert $ do
            _ <- runMigrationSilent generatedPrimaryMigration
            let
                drain = Sql.SqlBackendHooks $ \_ _ stmt ->
                    pure
                        stmt
                            { Sql.stmtQuery = \vs -> do
                                source <- Sql.stmtQuery stmt vs
                                liftIO $ void $ runConduit $ source .| CL.consume
                                pure (pure ())
                            }
                delayed backend =
                    setConnHooks
                        drain
                        backend
                            { Sql.connInsertSql = \_ _ ->
                                Sql.ISRSingle "INSERT INTO generated_primary(source) VALUES (?) /* on pull */"
                            , Sql.connPrepare = \sql -> do
                                stmt <- Sql.connPrepare backend sql
                                pure stmt{Sql.stmtQuery = \vs -> pure $ void $ liftIO $ Sql.stmtExecute stmt vs}
                            }
            local delayed $ insert_ (GeneratedPrimary 0 88)
            get (GeneratedPrimaryKey 89) >>= (@== Just (GeneratedPrimary 89 88))
        it "uses custom insert SQL registered under the original entity definition" $ runConnAssert $ do
            _ <- runMigrationSilent generatedPrimaryMigration
            let
                record = GeneratedPrimary 0 90
                registered =
                    Map.singleton (entityDef (Just record)) $
                        Sql.ISRSingle
                            "INSERT INTO generated_primary(source) VALUES (? + 10) RETURNING computed"
                lookupInsert conn =
                    conn
                        { Sql.connInsertSql = \def vs ->
                            Map.findWithDefault (Sql.connInsertSql conn def vs) def registered
                        }
            key <- local lookupInsert $ insert record
            key @== GeneratedPrimaryKey 101
            get key >>= (@== Just (GeneratedPrimary 101 100))
        it "does not request the generated key for insert_" $ runConnAssert $ do
            _ <- runMigrationSilent generatedPrimaryMigration
            let
                insertOnly = Sql.SqlBackendHooks $ \_ sql stmt -> do
                    assertBool (T.unpack sql) $ not $ "RETURNING" `T.isInfixOf` T.toUpper sql
                    pure stmt
            local (setConnHooks insertOnly) $ do
                insert_ (GeneratedPrimary 0 1)
                local (setConnVault Vault.empty) $
                    withReaderT SqlWriteBackend $
                        insert_ (GeneratedPrimary 0 2)
            get (GeneratedPrimaryKey 3) >>= (@== Just (GeneratedPrimary 3 2))
        it "passes the original generated key definition to insert_ adapters" $ runConnAssert $ do
            _ <- runMigrationSilent generatedPrimaryMigration
            let
                custom conn =
                    conn
                        { Sql.connInsertSql = \def _ ->
                            let
                                keyColumn
                                    | any (not . isFieldNotGenerated) (getEntityKeyFields def) = "DEFAULT"
                                    | otherwise = "?"
                             in
                                Sql.ISRManyKeys
                                    ( "INSERT INTO generated_primary(computed, source) VALUES ("
                                        <> keyColumn
                                        <> ", ?)"
                                    )
                                    []
                        }
            local custom $ do
                insert_ (GeneratedPrimary 0 60)
                withReaderT SqlWriteBackend $ insert_ (GeneratedPrimary 0 61)
            get (GeneratedPrimaryKey 61) >>= (@== Just (GeneratedPrimary 61 60))
            get (GeneratedPrimaryKey 62) >>= (@== Just (GeneratedPrimary 62 61))
        it "accepts a generated key prefix without modifying the single-row statement" $ runConnAssert $ do
            _ <- runMigrationSilent generatedPrimaryMigration
            let
                routed conn =
                    conn
                        { Sql.connInsertSql = \_ _ ->
                            Sql.ISRManyKeys
                                "INSERT INTO generated_primary(source) VALUES (?); -- supplied key"
                                [PersistInt64 51]
                        , Sql.connInsertManySql = Just $ \_ _ -> error "unexpected bulk insert"
                        }
            key <- local routed $ insert (GeneratedPrimary 0 50)
            key @== GeneratedPrimaryKey 51
            get key >>= (@== Just (GeneratedPrimary 51 50))
        it "builds RETURNING before an adapter terminates the insert" $ runConnAssert $ do
            _ <- runMigrationSilent generatedPrimaryMigration
            let
                decorate sql =
                    "/* trace /* nested */ ? */ "
                        <> T.replace "INSERT INTO" "insert /* inline ? */ InTo" sql
                        <> "; -- returning"
                terminated conn =
                    conn
                        { Sql.connInsertSql = \def inputs ->
                            case Sql.connInsertSql conn def inputs of
                                Sql.ISRSingle sql -> Sql.ISRSingle (decorate sql)
                                Sql.ISRManyKeys sql fs -> Sql.ISRManyKeys (decorate sql) fs
                                other -> other
                        }
            local terminated $ do
                key <- insert (GeneratedPrimary 0 52)
                key @== GeneratedPrimaryKey 53
                get key >>= (@== Just (GeneratedPrimary 53 52))
                let
                    checkPlain = Sql.SqlBackendHooks $ \_ sql stmt -> do
                        assertBool (T.unpack sql) $ not $ " RETURNING " `T.isInfixOf` sql
                        assertBool (T.unpack sql) $ "/* trace" `T.isPrefixOf` sql
                        assertBool (T.unpack sql) $ "/* inline ? */" `T.isInfixOf` sql
                        assertBool (T.unpack sql) $ "; -- returning" `T.isSuffixOf` sql
                        pure stmt
                local (setConnHooks checkPlain) $ insert_ (GeneratedPrimary 0 53)
                get (GeneratedPrimaryKey 54) >>= (@== Just (GeneratedPrimary 54 53))
        it "lets a routing adapter qualify the plain insert before execution" $ runConnAssert $ do
            rawExecute
                "CREATE TEMP TABLE generated_primary(computed BIGINT GENERATED ALWAYS AS (source + 1) STORED PRIMARY KEY, source BIGINT)"
                []
            let
                qualify = T.replace "\"generated_primary\"" "\"pg_temp\".\"generated_primary\""
                routed conn =
                    conn
                        { Sql.connInsertSql = \def inputs ->
                            case Sql.connInsertSql conn def inputs of
                                Sql.ISRSingle sql -> Sql.ISRSingle (qualify sql)
                                Sql.ISRManyKeys sql fs -> Sql.ISRManyKeys (qualify sql) fs
                                other -> other
                        }
                insertOnly = Sql.SqlBackendHooks $ \_ sql stmt -> do
                    assertBool (T.unpack sql) $ "\"pg_temp\"." `T.isInfixOf` sql
                    assertBool (T.unpack sql) $ not $ "RETURNING" `T.isInfixOf` sql
                    pure stmt
            local (setConnHooks insertOnly . routed) $ do
                insert_ (GeneratedPrimary 0 80)
                withReaderT SqlWriteBackend $ insert_ (GeneratedPrimary 0 81)
            count ([] :: [Filter GeneratedPrimary]) >>= (@== 2)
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
