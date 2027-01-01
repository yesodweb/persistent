module Database.Persist.SqlBackend.Internal.InsertSqlResult where

import qualified Data.Map as Map
import Data.Text (Text)
import Database.Persist.Types.Base (EntityDef (..), PersistValue)

data InsertSqlResult
    = ISRSingle Text
    | ISRInsertGet Text Text
    | -- | Supply the key columns in their record positions. Values after
      -- the last key can be omitted. Use PersistNull for generated columns
      -- whose values are absent from the insert bindings.
      ISRManyKeys Text [PersistValue]

-- The single-row builder predates the distinction between insert and
-- insert_. Pass the request through the entity extension map so existing
-- wrappers can decorate the final SQL, including schema and table names.
-- The reserved name cannot be an extra block in a model declaration.
-- Only the copy passed to the insert builder carries this request.
generatedKeyRequest :: Text
generatedKeyRequest = "\0persistent:generated-key"

requestGeneratedKey :: EntityDef -> EntityDef
requestGeneratedKey def =
    def{entityExtra = Map.insert generatedKeyRequest [] (entityExtra def)}

generatedKeyRequested :: EntityDef -> Bool
generatedKeyRequested = Map.member generatedKeyRequest . entityExtra
