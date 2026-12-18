{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE EmptyDataDecls #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module CustomConstraintTest where

import qualified Data.Text as T
import MyInit

share
    [mkPersist sqlSettings, mkMigrate "customConstraintMigrate"]
    [persistLowerCase|
CustomConstraint1
    some_field Text
    deriving Show

CustomConstraint2
    cc_id CustomConstraint1Id constraint=custom_constraint
    deriving Show

CustomConstraint3
    -- | This will lead to a constraint with the name custom_constraint3_cc_id1_fkey
    cc_id1 CustomConstraint1Id
    cc_id2 CustomConstraint1Id
    deriving Show
|]

share
    [mkPersist sqlSettings, mkMigrate "longForeignKeyMigrate"]
    [persistLowerCase|
FinancialInstitution
    name Text
RecurringInternationalPaymentInstruction
    billingCorrespondentFinancialInstitutionPrimary FinancialInstitutionId
    billingCorrespondentFinancialInstitutionSecondary FinancialInstitutionId
    payeeParentId FinancialInstitutionId
    settlementAccount FinancialInstitutionId noreference
    Foreign FinancialInstitution settlementAccountReference settlementAccount
|]

share
    [mkPersist sqlSettings, mkMigrate "sharedPrimaryKeyMigrate"]
    [persistLowerCase|
SharedKeyParent
    name Text
SharedKeyChild
    Id SharedKeyParentId
|]

clean :: (MonadUnliftIO m) => SqlPersistT m ()
clean = do
    rawExecute "drop table custom_constraint3" []
    rawExecute "drop table custom_constraint2" []
    rawExecute "drop table custom_constraint1" []

specs :: (MonadUnliftIO m, MonadFail m) => RunDb SqlBackend m -> Spec
specs runDb = do
    describe "shared primary key" $ before_ (runDb cleanSharedKeys) $ after_ (runDb cleanSharedKeys) $ do
        it "leaves the ID unconstrained on both migration passes" $ runDb $ do
            void $ runMigrationSilent sharedPrimaryKeyMigrate
            insertKey (SharedKeyChildKey (toSqlKey 1)) SharedKeyChild
            remaining <- getMigration sharedPrimaryKeyMigrate
            liftIO $ remaining `shouldBe` []

    describe "custom constraint used in migration" $ before_ (runDb $ void $ runMigrationSilent customConstraintMigrate) $ after_ (runDb clean) $ do
        it "custom constraint is actually created" $ runDb $ do
            void $ runMigrationSilent customConstraintMigrate -- run a second time to ensure the constraint isn't dropped
            let
                query =
                    T.concat
                        [ "SELECT COUNT(*) "
                        , "FROM information_schema.key_column_usage "
                        , "WHERE ordinal_position=1 "
                        , "AND referenced_table_name=? "
                        , "AND referenced_column_name=? "
                        , "AND table_name=? "
                        , "AND column_name=? "
                        , "AND constraint_name=?"
                        ]
            [Single exists_] <-
                rawSql
                    query
                    [ PersistText "custom_constraint1"
                    , PersistText "id"
                    , PersistText "custom_constraint2"
                    , PersistText "cc_id"
                    , PersistText "custom_constraint"
                    ]
            liftIO $ 1 @?= (exists_ :: Int)

        it "allows multiple constraints on a single column" $ runDb $ do
            -- Here we add another foreign key on the same column where the
            -- default one already exists. In practice, this could be
            -- a compound key with another field.
            rawExecute
                "ALTER TABLE custom_constraint3 ADD CONSTRAINT extra_constraint FOREIGN KEY(cc_id1) REFERENCES custom_constraint1(id)"
                []
            -- This is where the error is thrown in `getColumn`
            _ <- getMigration customConstraintMigrate
            pure ()

    describe "long foreign key names" $
        after_ (runDb cleanLongForeignKeys) $
            it "creates stable, distinct constraints for implicit and declared foreign keys" $
                runDb $ do
                    runMigration longForeignKeyMigrate
                    let
                        table = "recurring_international_payment_instruction"
                    names <-
                        rawSql
                            "SELECT column_name, constraint_name FROM information_schema.key_column_usage \
                            \WHERE constraint_schema = DATABASE() AND table_name = ? \
                            \AND referenced_table_name = 'financial_institution'"
                            [PersistText table]
                    -- These names persist in existing schemas across package upgrades.
                    let
                        expected :: [(Text, Text)]
                        expected =
                            [
                                ( "billing_correspondent_financial_institution_primary"
                                , table <> "_bil_e6b5497b090f1d87"
                                )
                            ,
                                ( "billing_correspondent_financial_institution_secondary"
                                , table <> "_bil_ec1ae8ad72f0ef34"
                                )
                            , ("payee_parent_id", table <> "_payee_parent_id_fkey")
                            , ("settlement_account", table <> "sett_a891115670243fa6")
                            ]
                    liftIO $
                        [(col, name) | (Single col, Single name) <- names] `shouldMatchList` expected
                    remaining <- getMigration longForeignKeyMigrate
                    liftIO $ remaining `shouldBe` []
  where
    cleanSharedKeys = do
        rawExecute "DROP TABLE IF EXISTS shared_key_child" []
        rawExecute "DROP TABLE IF EXISTS shared_key_parent" []

    cleanLongForeignKeys = do
        rawExecute "DROP TABLE IF EXISTS recurring_international_payment_instruction" []
        rawExecute "DROP TABLE IF EXISTS financial_institution" []
