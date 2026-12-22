-- | Internal support for @persistent-qq@. Changes to this module are not
-- reflected in the major version of the package.
--
-- @since 2.18.1.2
module Database.Persist.Sql.Raw.Internal.QQ
    ( SqlPart (..)
    , renderQuery
    , rawSqlWith
    ) where

import Data.Text (Text)
import qualified Data.Text as T
import Database.Persist.Sql.Raw (rawSqlWith)
import Database.Persist.Sql.Raw.Internal

-- | Keep SQL text separate from the placeholders generated for bound values.
--
-- @since 2.18.1.2
data SqlPart = SqlText Text | SqlParams Text

-- | Only the original @??@s can select entities. Escaping a PostgreSQL
-- operator before expanding those placeholders would turn it into one.
--
-- @since 2.18.1.2
renderQuery :: Text -> [SqlPart] -> [Text] -> Text
renderQuery backend parts columns =
    renderFragments escape columns (split [] parts)
  where
    (dialect, escape) = case backend of
        "postgresql" -> (PostgreSQL, escapeQuestionMarks)
        "sqlite" -> (SQLite, quoteQuestionMarks)
        "mysql" -> (MySQL, quoteQuestionMarks)
        _ -> (PostgreSQL, id)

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
        | backend == "postgresql" && "?" `T.isPrefixOf` s = "? "
    separate s _ = s

-- SQLite and MySQL treat a bare question mark as a positional parameter.
-- Quote each run together so that adjacent quotes do not add an apostrophe.
quoteQuestionMarks :: Text -> Text
quoteQuestionMarks s
    | T.any (== '?') s = T.concat $ map quote $ T.groupBy sameKind s
    | otherwise = s
  where
    sameKind a b = (a == '?') == (b == '?')
    quote t
        | "?" `T.isPrefixOf` t = "'" <> t <> "'"
        | otherwise = t
