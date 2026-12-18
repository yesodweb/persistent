{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Database.Persist.TH.SharedPrimaryKeyImportedSpec where

import TemplateTestImports

import Control.Monad.IO.Class
import Data.Proxy
import Database.Persist
import Database.Persist.Sql
import Database.Persist.Sql.Util
import Database.Persist.TH
import Language.Haskell.TH
import Test.Hspec

import Database.Persist.TH.SharedPrimaryKeySpec (User, UserId)
import qualified Database.Persist.TH.SharedPrimaryKeySpec as Imported

mkPersistWith
    sqlSettings
    $(discoverEntities)
    [persistLowerCase|

ProfileX
    Id      UserId
    email   String

QualifiedProfile
    Id Imported.UserId

External
    name String

ScalarProfile
    Id Imported.ExternalId

|]

-- This test is very similar to the one in SharedPrimaryKeyTest, but it is
-- able to use 'UserId' directly, since the type is imported from another
-- module.
spec :: Spec
spec = describe "Shared Primary Keys Imported" $ do
    describe "PersistFieldSql" $ do
        it "should match underlying key" $ do
            sqlType (Proxy @UserId)
                `shouldBe` sqlType (Proxy @ProfileXId)

    describe "getEntityId FieldDef" $ do
        it "should match underlying primary key" $ do
            let
                getSqlType :: (PersistEntity a) => Proxy a -> SqlType
                getSqlType p =
                    case getEntityId (entityDef p) of
                        EntityIdField fd ->
                            fieldSqlType fd
                        _ ->
                            SqlOther "Composite Key"
            getSqlType (Proxy @User)
                `shouldBe` getSqlType (Proxy @ProfileX)

    it "recognizes a qualified entity key" $ do
        fieldReference (persistFieldDef QualifiedProfileId)
            `shouldBe` ForeignRef (EntityNameHS "User")

    it "keeps a qualified scalar ID distinct from a local entity key" $ do
        fieldReference (persistFieldDef ScalarProfileId)
            `shouldBe` ForeignRef (EntityNameHS "ScalarProfile")

    describe "foreign reference should work" $ do
        it "should have a foreign reference" $ do
            let
                Just fd =
                    getEntityIdField (entityDef (Proxy @ProfileX))
            fieldReference fd
                `shouldBe` ForeignRef (EntityNameHS "User")
