{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module SchemaTest
    ( specsWith
    , migration
    , crossSchemaSpecsWith
    , crossSchemaMigration
    ) where

import qualified Data.Text as T
import Init

-- Different primary keys make it possible to detect a lookup in the wrong schema.
share
    [mkPersist sqlSettings, mkMigrate "migration"]
    [persistLowerCase|
DefaultSchemaEntity sql=schema_entity
    bar Int
    Primary bar
    deriving Eq Show

SchemaEntity schema=foo sql=schema_entity
    Id sql=qualified_id
    bar Int
    UniqueSchemaBar bar
    deriving Eq Show

SchemaChild schema=foo
    parent SchemaEntityId
    deriving Eq Show
|]

share
    [mkPersist sqlSettings, mkMigrate "crossSchemaMigration"]
    [persistLowerCase|
CrossParent schema=foo
    name Int

CrossChild
    parent CrossParentId
    deriving Eq Show

ReverseChild schema=foo
    child CrossChildId

ExplicitParent schema=foo
    code Int
    Primary code

ExplicitChild
    code Int
    Foreign ExplicitParent parent code
    deriving Eq Show
|]

specsWith :: (Runner SqlBackend m) => RunDb SqlBackend m -> Spec
specsWith runDb = describe "schema-qualified tables" $ do
    it "migrates same-named tables and their foreign keys only once" $ runDb $ do
        again <- getMigration migration
        liftIO $ again @?= []
    it "keeps reads and writes separate from the default schema" $ runDb $ do
        key <- insert $ SchemaEntity 42
        other <- insert $ DefaultSchemaEntity 43
        update key [SchemaEntityBar +=. 2]
        row <- get key
        otherRow <- get other
        raw <- rawSql "SELECT ?? FROM foo.schema_entity" []
        liftIO $ row @?= Just (SchemaEntity 44)
        liftIO $ otherRow @?= Just (DefaultSchemaEntity 43)
        liftIO $ raw @?= [Entity key $ SchemaEntity 44]
    it "uses the qualified table for bulk inserts and upserts" $ runDb $ do
        putMany [SchemaEntity 10, SchemaEntity 20]
        _ <- upsert (SchemaEntity 10) [SchemaEntityBar +=. 1]
        rows <- selectList [] [Asc SchemaEntityBar]
        liftIO $ map entityVal rows @?= [SchemaEntity 11, SchemaEntity 20]
    it "references the primary key in the specified schema" $ runDb $ do
        key <- insert $ SchemaEntity 42
        child <- insert $ SchemaChild key
        row <- get child
        liftIO $ row @?= Just (SchemaChild key)

crossSchemaSpecsWith :: (Runner SqlBackend m) => RunDb SqlBackend m -> Spec
crossSchemaSpecsWith runDb = describe "cross-schema foreign keys" $ do
    it "preserves implicit and explicit references on a second migration" $ runDb $ do
        again <- getMigration crossSchemaMigration
        liftIO $ again @?= []
    it "replaces a foreign key when only the target schema changes" $ runDb $ do
        let
            parent = setEntitySchema Nothing $ entityDef (Proxy :: Proxy CrossParent)
            child = entityDef (Proxy :: Proxy CrossChild)
            replacesKey [dropKey, addKey] =
                " DROP " `T.isInfixOf` dropKey && " REFERENCES " `T.isInfixOf` addKey
            replacesKey _ = False
        plan <- getMigration $ migrate [parent, child] child
        liftIO $ plan `shouldSatisfy` replacesKey
    it "accepts references to rows in another schema" $ runDb $ do
        parent <- insert $ CrossParent 1
        child <- insert $ CrossChild parent
        insert_ $ ReverseChild child
        insert_ $ ExplicitParent 2
        insert_ $ ExplicitChild 2
