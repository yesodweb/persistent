module Database.Persist.SqlBackend.Internal.InsertSqlResult where

import Data.Text (Text)
import qualified Data.Vault.Strict as Vault
import Database.Persist.Types.Base (EntityDef, PersistValue)
import System.IO.Unsafe (unsafePerformIO)

data InsertSqlResult
    = ISRSingle Text
    | ISRInsertGet Text Text
    | -- | Supply the key columns in their record positions. Values after
      -- the last key can be omitted. Use PersistNull for generated columns
      -- whose values are absent from the insert bindings.
      ISRManyKeys Text [PersistValue]

-- | Allow a backend to provide a plain statement for a returning insert.
-- The adapter can decline if the statement was customized.
plainInsertKey :: Vault.Key (EntityDef -> Text -> Maybe Text)
plainInsertKey = unsafePerformIO Vault.newKey
{-# NOINLINE plainInsertKey #-}
