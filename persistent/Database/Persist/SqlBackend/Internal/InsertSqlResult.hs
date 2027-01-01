module Database.Persist.SqlBackend.Internal.InsertSqlResult where

import Data.Text (Text)
import Database.Persist.Types.Base (PersistValue)

data InsertSqlResult
    = ISRSingle Text
    | ISRInsertGet Text Text
    | -- | Supply the key columns in their record positions. Values after
      -- the last key can be omitted. Use PersistNull for generated columns
      -- whose values are absent from the insert bindings.
      ISRManyKeys Text [PersistValue]
