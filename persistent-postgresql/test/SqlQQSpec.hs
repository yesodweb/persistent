{-# LANGUAGE QuasiQuotes #-}

module SqlQQSpec (spec) where

import Data.Acquire (with)
import qualified Data.Conduit as C
import qualified Data.Conduit.List as CL
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Text as T
import qualified PersistentTestModels as Models
import PgInit

spec :: Spec
spec = describe "sqlQQ" $ do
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
