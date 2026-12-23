-- | Internal support for @persistent-qq@. Changes to this module are not
-- reflected in the major version of the package.
--
-- @since 2.18.1.2
module Database.Persist.Sql.Raw.Internal.QQ
    ( SqlPart (..)
    , renderQueryForBackend
    , renderQuery
    , rawQueryResWith
    , rawSqlWith
    ) where

import Control.Monad.IO.Class (MonadIO)
import Control.Monad.Reader (MonadReader)
import Data.Text (Text)
import qualified Data.Text as T
import Database.Persist.Class.PersistStore (BackendCompatible)
import Database.Persist.Sql.Raw (rawQueryResWith, rawSqlWith)
import Database.Persist.Sql.Raw.Internal
import Database.Persist.SqlBackend (SqlBackend)

-- | Keep SQL text separate from the placeholders generated for bound values.
--
-- @since 2.18.1.2
data SqlPart = SqlText Text | SqlParams Text

-- | Choose the connection's quoting rules for the entire query before
-- filling in the entity column lists.
--
-- @since 2.18.1.2
renderQueryForBackend
    :: (MonadIO m, MonadReader backend m, BackendCompatible SqlBackend backend)
    => [SqlPart] -> [Text] -> m Text
renderQueryForBackend parts columns = do
    -- Dropping a splice could turn two subtraction signs into a comment
    -- and hide a mode-dependent string later on the line.
    dialect <- getSqlDialect (map partText parts)
    pure $ renderQuery dialect parts columns
  where
    partText (SqlText s) = s
    partText (SqlParams s) = s

-- | Only the original @??@s can select entities. Escaping a PostgreSQL
-- operator before expanding those placeholders would turn it into one.
--
-- @since 2.18.1.2
renderQuery :: SqlDialect -> [SqlPart] -> [Text] -> Text
renderQuery dialect parts columns =
    renderFragments escape columns (split [] parts)
  where
    escape = case dialect of
        PostgreSQL{} -> escapeQuestionMarks
        SQLite -> quoteQuestionMarks
        MySQL{} -> quoteQuestionMarks
        Other -> id

    -- Scan consecutive SQL text together. A quote or comment can span
    -- a table or column splice, but a bound value must be outside both.
    split acc [] = sql acc
    split acc (SqlText s : rest) = split (s : acc) rest
    split acc (SqlParams s : rest) =
        sql acc ++ Verbatim (separate s rest) : split [] rest

    sql acc
        | T.any (== '?') s = fragments dialect s
        | otherwise = [Plain s]
      where
        s = T.concat (reverse acc)

    -- Without a separator, #{doc}?#{key} becomes ???? and the driver
    -- consumes both parameters as escapes.
    separate "?" (SqlText s : _)
        | PostgreSQL{} <- dialect, "?" `T.isPrefixOf` s = "? "
    separate s _ = s

-- The scanner keeps each run of question marks and any SQLite parameter
-- number in its own fragment. Quote the entire fragment as one literal.
quoteQuestionMarks :: Text -> Text
quoteQuestionMarks s
    | "?" `T.isPrefixOf` s = "'" <> s <> "'"
    | otherwise = s
