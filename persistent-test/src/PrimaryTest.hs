{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module PrimaryTest where

import Init

-- mpsGeneric = False is due to a bug or at least lack of a feature in mkKeyTypeDec TH.hs
share
    [mkPersist persistSettings{mpsGeneric = False}, mkMigrate "migration"]
    [persistLowerCase|
  Foo
    name String
    Primary name

  Bar
    quux FooId

  Trees sql=trees
    name String
    parent String Maybe
    Primary name
    Foreign Trees fkparent parent

  CompositePrimary
    name String
    age Int
    Primary name age

  ReversedPrimary
    a Int
    label String
    b Int
    Primary b a
    deriving Eq Show
|]

cleanDB
    :: (MonadIO m, PersistQuery backend, PersistEntityBackend Foo ~ backend)
    => ReaderT backend m ()
cleanDB = do
    deleteWhere ([] :: [Filter Foo])
    deleteWhere ([] :: [Filter Bar])

specsWith :: (MonadIO m, MonadFail m) => RunDb SqlBackend m -> Spec
specsWith runDb = describe "primary key reference" $ do
    it "insert a primary reference" $ runDb $ do
        kf <- insert $ Foo "name"
        _kb <- insert $ Bar kf
        return ()
    it "uses RawSql for a Primary key" $ runDb $ do
        key <- insert $ Foo "name"
        keyFromRaw <- rawSql "SELECT name FROM foo LIMIT 1" []
        [key] @== keyFromRaw
    it "returns the key as serialized by PersistField" $ runDb $ do
        -- Packing a String into Text replaces an unpaired surrogate.
        key <- insert (Foo "\xD800")
        key @== FooKey "\xFFFD"
    it "returns the inserted row even when its reversed key also exists" $ runDb $ do
        let
            fresh = ReversedPrimary 10 "new" 20
        insert_ (ReversedPrimary 20 "existing" 10)
        row <- insertEntity fresh
        row @== Entity (ReversedPrimaryKey 20 10) fresh
    it "selects non-adjacent key columns in Primary order" $ runDb $ do
        let
            rows = [ReversedPrimary 1 "first" 2, ReversedPrimary 3 "second" 4]
            expected = [ReversedPrimaryKey 2 1, ReversedPrimaryKey 4 3]
        keys <- insertMany rows
        keys @== expected
        selected <- selectKeysList [ReversedPrimaryA <. 10] [Asc ReversedPrimaryA]
        selected @== expected
    describe "keyFromRecordM" $ do
        it "works on singleton case" $ do
            let
                foo = Foo "hello"
                fooKey = fmap ($ foo) keyFromRecordM
            fooKey `shouldBe` Just (FooKey "hello")
        it "works on multiple fields" $ do
            let
                name = "hello"
                age = 31
                rec = CompositePrimary name age
            fmap ($ rec) keyFromRecordM
                `shouldBe` Just (CompositePrimaryKey name age)
