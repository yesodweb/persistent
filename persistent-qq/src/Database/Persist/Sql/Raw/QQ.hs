{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -fno-warn-unused-imports #-}

-- |
-- @since 2.9.0
--
-- Module: module Database.Persist.Sql.Raw.QQ
-- Description: QuasiQuoters for performing raw sql queries
--
-- These quasiquoters run the corresponding raw SQL functions from
-- "Database.Persist.Sql". See 'sqlQQ' for the shared interpolation syntax.
module Database.Persist.Sql.Raw.QQ
    ( -- * Sql QuasiQuoters
      queryQQ
    , queryResQQ
    , sqlQQ
    , executeQQ
    , executeCountQQ
    , ToRow (..)
    ) where

import Control.Arrow (first)
import qualified Data.List as List
import Data.List.NonEmpty (NonEmpty (..), (<|))
import qualified Data.List.NonEmpty as NonEmpty
import Data.Monoid (mempty, (<>))
import Data.Text (Text)
import qualified Data.Text as Text
import Language.Haskell.Meta.Parse
import qualified Language.Haskell.TH as TH
import Language.Haskell.TH.Quote
import Prelude

import Database.Persist
import Database.Persist.Class (toPersistValue)
import Database.Persist.Sql
import Database.Persist.Sql.Raw.Internal.QQ
    ( SqlPart (..)
    , rawQueryResWith
    , rawSqlWith
    , renderQueryForBackend
    )

class ToRow a where
    toRow :: a -> NonEmpty PersistValue

instance (PersistField a) => ToRow (Single a) where
    toRow (Single a) = toPersistValue a :| []

instance (PersistField a, PersistField b) => ToRow (a, b) where
    toRow (a, b) = toPersistValue a <| toRow (Single b)

instance (PersistField a, PersistField b, PersistField c) => ToRow (a, b, c) where
    toRow (a, b, c) = toPersistValue a <| toRow (b, c)

instance
    (PersistField a, PersistField b, PersistField c, PersistField d)
    => ToRow (a, b, c, d)
    where
    toRow (a, b, c, d) = toPersistValue a <| toRow (b, c, d)

instance
    (PersistField a, PersistField b, PersistField c, PersistField d, PersistField e)
    => ToRow (a, b, c, d, e)
    where
    toRow (a, b, c, d, e) = toPersistValue a <| toRow (b, c, d, e)

data Token
    = Literal String
    | Value String
    | Values String
    | Rows String
    | TableName String
    | ColumnName String
    deriving (Show)

parseHaskell :: (String -> Token) -> String -> String -> [Token]
parseHaskell cons = go
  where
    go a [] = [Literal (reverse a)]
    go a ('\\' : x : xs) = go (x : a) xs
    go a ['\\'] = go ('\\' : a) []
    go a ('}' : xs) = cons (reverse a) : parseStr [] xs
    go a (x : xs) = go (x : a) xs

parseStr :: String -> String -> [Token]
parseStr a [] = [Literal (reverse a)]
parseStr a ('\\' : x : xs) = parseStr (x : a) xs
parseStr a ['\\'] = parseStr ('\\' : a) []
parseStr a ('#' : '{' : xs) = Literal (reverse a) : parseHaskell Value [] xs
parseStr a ('%' : '{' : xs) = Literal (reverse a) : parseHaskell Values [] xs
parseStr a ('*' : '{' : xs) = Literal (reverse a) : parseHaskell Rows [] xs
parseStr a ('^' : '{' : xs) = Literal (reverse a) : parseHaskell TableName [] xs
parseStr a ('@' : '{' : xs) = Literal (reverse a) : parseHaskell ColumnName [] xs
parseStr a (x : xs) = parseStr (x : a) xs

type Query = ([SqlPart], [[PersistValue]])

interpolateValue :: (PersistField a) => a -> Query -> Query
interpolateValue x (sql, vals) =
    (SqlParams "?" : sql, [toPersistValue x] : vals)

interpolateValues :: (PersistField a) => NonEmpty a -> Query -> Query
interpolateValues xs (sql, vals) =
    (SqlParams (mkPlaceholders values) : sql, NonEmpty.toList values : vals)
  where
    values = NonEmpty.map toPersistValue xs

interpolateRows :: (ToRow a) => NonEmpty a -> Query -> Query
interpolateRows xs (sql, vals) =
    (SqlParams placeholders : sql, values : vals)
  where
    rows :: NonEmpty (NonEmpty PersistValue)
    rows = NonEmpty.map toRow xs

    n = NonEmpty.length rows
    placeholders = n `timesCommaSeparated` mkPlaceholders (NonEmpty.head rows)
    values = List.concatMap NonEmpty.toList $ NonEmpty.toList rows

mkPlaceholders :: NonEmpty a -> Text
mkPlaceholders values = "(" <> n `timesCommaSeparated` "?" <> ")"
  where
    n = NonEmpty.length values

timesCommaSeparated :: Int -> Text -> Text
timesCommaSeparated n = Text.intercalate "," . replicate n

makeExpr :: TH.ExpQ -> [Token] -> TH.ExpQ
makeExpr fun toks = do
    [|
        do
            (sql, vals) <- $(go toks)
            $(fun) (renderQueryForBackend sql) (concat vals)
        |]
  where
    go :: [Token] -> TH.ExpQ
    go [] =
        [|return ([], [])|]
    go (Literal a : xs) =
        [|first (SqlText (Text.pack a) :) <$> $(go xs)|]
    go (Value a : xs) =
        [|interpolateValue $(reifyExp a) <$> $(go xs)|]
    go (Values a : xs) =
        [|interpolateValues $(reifyExp a) <$> $(go xs)|]
    go (Rows a : xs) =
        [|interpolateRows $(reifyExp a) <$> $(go xs)|]
    go (ColumnName a : xs) =
        [|
            getFieldName $(reifyExp a) >>= \field ->
                first (SqlText field :) <$> $(go xs)
            |]
    go (TableName a : xs) = do
        [|
            getTableName (error "record" :: $(TH.conT (TH.mkName a))) >>= \table ->
                first (SqlText table :) <$> $(go xs)
            |]

reifyExp :: String -> TH.Q TH.Exp
reifyExp s =
    case parseExp s of
        Left e -> TH.reportError e >> [|mempty|]
        Right v -> return v

makeQQ :: TH.Q TH.Exp -> QuasiQuoter
makeQQ x =
    QuasiQuoter
        (makeExpr x . parseStr [])
        (error "Cannot use qc as a pattern")
        (error "Cannot use qc as a type")
        (error "Cannot use qc as a dec")

-- These queries run immediately and do not expand entity selections.
makeSimpleQQ :: TH.ExpQ -> QuasiQuoter
makeSimpleQQ fun = makeQQ [|\render vals -> render [] >>= \sql -> $(fun) sql vals|]

-- | Run 'rawSql' with splices for values, tables and columns.
--
-- Use @#{value}@ to bind a parameter. A question mark written in the
-- quasiquote is part of the SQL. For example, on PostgreSQL you can use
-- the JSON operators @?@, @?|@ and @?&@ directly (since 2.12.0.8).
--
-- > [sqlQQ| SELECT '{"who?": true}'::jsonb ? #{key} |]
--
-- Here only @key@ is bound. Use @SELECT \'?\'@ to return a question mark
-- as text. On SQLite and MySQL, @SELECT ?@ also returns that string.
-- SQLite numbered markers such as @?1@ become literal text, too. To use
-- the same value twice, repeat the splice, as in @SELECT #{v}, #{v}@.
--
-- In 'sqlQQ', @??@ still selects the columns of an 'Entity'. PostgreSQL
-- also accepts the existing @??@ escape after the entity placeholders
-- have been filled.
--
-- Direct calls to 'rawSql' still use @?@ for parameters.
--
-- Here is a small example:
--
-- Given the following simple model:
--
-- @
-- Category
--   rgt Int default=0
--   lft Int default=0
--   nam Text
-- @
--
-- We can now execute this raw query:
--
-- @
-- let lft = 10 :: `Int`
--     rgt = 20 :: `Int`
--     width = rgt `-` lft
--     nams = "first" `:|` ["second", "third"]
--  in [sqlQQ|
--       DELETE FROM ^{Category} WHERE \@{CategoryLft} BETWEEN \#{lft} AND \#{rgt};
--       UPDATE category SET \@{CategoryRgt} = \@{CategoryRgt} - \#{width} WHERE \@{CategoryRgt} > \#{rgt};
--       UPDATE category SET \@{CategoryLft} = \@{CategoryLft} - \#{width} WHERE \@{CategoryLft} > \#{rgt};
--       SELECT ?? FROM ^{Category} WHERE ^{Category}.\@{CategoryNam} IN %{nams};
--       INSERT INTO ^{Category}(\@{CategoryNam}) VALUES *{`Single` `<$>` nams};
--     |]
-- @
--
-- - @^{TableName}@ looks up the table's name and escapes it
-- - @\@{ColumnName}@ looks up the column's name and properly escapes it
-- - @#{value}@ inserts the value via the usual parameter substitution mechanism
-- - @%{values}@ inserts comma separated values (of a 'Data.List.NonEmpty.NonEmpty' list) (since 2.9.1)
-- - @*{rows}@ inserts a 'Data.List.NonEmpty.NonEmpty' list of tuples for use with a multirow @INSERT@ statement (since 2.9.2)
--
-- @since 2.9.0
sqlQQ :: QuasiQuoter
sqlQQ = makeQQ [|rawSqlWith|]

-- | Analoguous to 'Database.Persist.Sql.rawExecute'
--
-- @since 2.9.0
executeQQ :: QuasiQuoter
executeQQ = makeSimpleQQ [|rawExecute|]

-- | Analoguous to 'Database.Persist.Sql.rawExecuteCount'
--
-- @since 2.9.0
executeCountQQ :: QuasiQuoter
executeCountQQ = makeSimpleQQ [|rawExecuteCount|]

-- | Analoguous to 'Database.Persist.Sql.rawQuery'
--
-- @since 2.9.0
queryQQ :: QuasiQuoter
queryQQ = makeSimpleQQ [|rawQuery|]

-- | Analoguous to 'Database.Persist.Sql.rawQueryRes'
--
-- The query uses the connection's quoting rules at each acquisition.
--
-- @since 2.9.0
queryResQQ :: QuasiQuoter
queryResQQ = makeQQ [|\render -> rawQueryResWith (render [])|]
