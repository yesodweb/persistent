{-# LANGUAGE DeriveFoldable #-}

-- | Internal support for @persistent-qq@. Changes to this module are not
-- reflected in the major version of the package.
--
-- @since 2.18.1.3
module Database.Persist.Sql.Raw.Internal.QQ
    ( SqlPart (..)
    , renderQueryForBackend
    , renderQuery
    , rawQueryResWith
    , rawSqlWith
    ) where

import Control.Exception (evaluate, throw)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Reader (MonadReader)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import qualified Data.Text as T
import Database.Persist.Class.PersistStore (BackendCompatible)
import Database.Persist.Sql.Raw (rawQueryResWith, rawSqlWith)
import Database.Persist.Sql.Raw.Internal
import Database.Persist.SqlBackend (SqlBackend)
import Database.Persist.Types (PersistException (PersistInvalidField))

-- | SQL and value splices in source order. Folding yields the parameters
-- in binding order. The renderer only needs the shape of each splice.
--
-- @since 2.18.1.3
data SqlPart a
    = SqlText Text
    | SqlParam a
    | SqlValues (NonEmpty a)
    | SqlRows (NonEmpty (NonEmpty a))
    deriving (Foldable)

-- | Choose the connection's quoting rules for the entire query before
-- filling in the entity column lists.
--
-- @since 2.18.1.3
renderQueryForBackend
    :: (MonadIO m, MonadReader backend m, BackendCompatible SqlBackend backend)
    => [SqlPart a] -> [Text] -> m Text
renderQueryForBackend parts columns = do
    -- One marker per splice keeps adjacent operators separate without
    -- building the full list of placeholders twice.
    dialect <- getSqlDialect (map preview parts)
    -- Validate every splice before logging or looking up a statement.
    liftIO $ evaluate $ renderQuery dialect parts columns
  where
    preview (SqlText s) = s
    preview _ = "?"

-- | Only the original @??@s can select entities. Escaping a PostgreSQL
-- operator before expanding those placeholders would turn it into one.
--
-- @since 2.18.1.3
renderQuery :: SqlDialect -> [SqlPart a] -> [Text] -> Text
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
    split acc []
        | T.any (== '?') s = questionMarkFragments dialect s
        | otherwise = [Plain s]
      where
        s = T.concat (reverse acc)
    split acc (SqlText s : rest) = split (s : acc) rest
    split acc (SqlParam _ : rest) = splice acc (scalar rest) rest
    split acc (SqlValues xs : rest) = splice acc (row (NE.length xs)) rest
    split acc (SqlRows (first :| rows) : rest)
        | all ((== width) . NE.length) rows =
            splice acc (T.intercalate "," $ replicate (1 + length rows) (row width)) rest
        | otherwise =
            throw $
                PersistInvalidField "All rows in *{...} must have the same number of fields"
      where
        width = NE.length first

    -- Scan one marker with its prefix. If it lands inside quoted SQL or a
    -- comment it cannot bind a value. Remove just that last marker before
    -- processing any handwritten question marks adjacent to the splice.
    splice acc markers rest =
        go $ questionMarkFragments dialect (T.concat (reverse ("?" : acc)))
      where
        done = Verbatim markers : split [] rest
        go [Plain "?"] = done
        go [Plain s]
            | Just prefix <- T.stripSuffix "?" s = Plain prefix : done
        go (part : more@(_ : _)) = part : go more
        go _ =
            throw $
                PersistInvalidField "A SQL value splice cannot appear inside a quote or comment"

    -- Without a separator, #{doc}?#{key} becomes ???? and the driver
    -- consumes both parameters as escapes.
    scalar (SqlText s : _)
        | PostgreSQL{} <- dialect, "?" `T.isPrefixOf` s = "? "
    scalar _ = "?"

    row width = "(" <> T.intercalate "," (replicate width "?") <> ")"

-- The scanner keeps each run of question marks and any SQLite parameter
-- number in its own fragment. Quote the entire fragment as one literal.
quoteQuestionMarks :: Text -> Text
quoteQuestionMarks s
    | "?" `T.isPrefixOf` s = "'" <> s <> "'"
    | otherwise = s
