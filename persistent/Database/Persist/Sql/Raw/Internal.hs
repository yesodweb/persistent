-- | Internal helpers for handling SQL placeholders. Changes to this module
-- are not reflected in the major version of the package.
--
-- @since 2.18.1.1
module Database.Persist.Sql.Raw.Internal
    ( substituteEntityPlaceholders
    , escapePostgresqlPlaceholders
    , renderFragments
    , escapeQuestionMarks
    , Fragment (..)
    , SqlDialect (..)
    , fragments
    ) where

import Control.Applicative ((<|>))
import Control.Monad (guard, void)
import qualified Data.Attoparsec.Text as A
import Data.Char (isAlphaNum, isSpace)
import Data.Text (Text)
import qualified Data.Text as T

-- | Expand only as many unquoted @??@s as the result type requires. Any
-- remaining @??@s may be escaped operators for the database driver.
substituteEntityPlaceholders :: [Text] -> Text -> Text
substituteEntityPlaceholders [] sql = sql
substituteEntityPlaceholders columns sql = renderFragments id columns (fragments PostgreSQL sql)

-- | Expand entity placeholders and escape the remaining plain SQL. Quoted
-- text, generated parameters and the column lists pass through unchanged.
--
-- @since 2.18.1.2
renderFragments :: (Text -> Text) -> [Text] -> [Fragment] -> Text
renderFragments escape columns = T.concat . go columns
  where
    go [] rest = map renderPart rest
    go remaining [] =
        error $
            "rawSql: missing '??' entity placeholders ("
                <> show (length remaining)
                <> " remaining)"
    go (c : cs) (Plain s : rest)
        | (before, after) <- T.breakOn "??" s
        , not (T.null after) =
            escape before : c : go cs (Plain (T.drop 2 after) : rest)
    go cs (part : rest) = renderPart part : go cs rest
    renderPart (Plain s) = escape s
    renderPart (Verbatim s) = s

-- | @postgresql-simple@ recognizes placeholders even in quoted text.
-- Escape those question marks before the driver formats the parameters.
escapePostgresqlPlaceholders :: Text -> Text
escapePostgresqlPlaceholders sql
    | not (T.any (== '?') sql) = sql
    | otherwise = T.concat $ map escape (fragments PostgreSQL sql)
  where
    escape (Verbatim s) = escapeQuestionMarks s
    escape (Plain s) = s

-- | Leave existing driver escapes intact. Only a lone question mark
-- needs to be doubled, including at the end of an odd-length run.
--
-- @since 2.18.1.2
escapeQuestionMarks :: Text -> Text
escapeQuestionMarks s
    | T.any (== '?') s =
        T.intercalate "??" $ map (T.replace "?" "??") $ T.splitOn "??" s
    | otherwise = s

-- | SQL in which placeholders may be expanded, or text to be left alone.
--
-- @since 2.18.1.2
data Fragment = Plain Text | Verbatim Text

-- | Quoting and comment conventions for recognizing SQL placeholders.
--
-- @since 2.18.1.2
data SqlDialect = PostgreSQL | SQLite | MySQL deriving (Eq)

-- | A quote in a comment or an identifier must not hide a placeholder.
-- Square brackets quote identifiers in SQLite, but may contain SQL
-- expressions in PostgreSQL array subscripts.
--
-- @since 2.18.1.2
fragments :: SqlDialect -> Text -> [Fragment]
fragments dialect sql =
    case A.parseOnly (A.many' fragment <* A.endOfInput) sql of
        Right parts -> parts
        Left _ -> [Plain sql]
  where
    fragment =
        Verbatim . fst <$> A.match quoted
            <|> Plain <$> A.takeWhile1 isIdentifier
            <|> Plain <$> A.takeWhile1 isPunctuation
            <|> Plain . T.singleton <$> A.anyChar
    -- Keep identifiers together so the last letter of a word cannot
    -- introduce an E'...' string, or a '$' inside it start a dollar quote.
    isIdentifier c = isAlphaNum c || c == '_' || c == '$'
    isPunctuation c =
        not
            ( isIdentifier c
                || c `elem` ("'\"`-/" :: String)
                || (dialect == SQLite && c == '[')
                || (dialect == MySQL && c == '#')
            )

    quoted =
        A.string "--" *> dashComment
            <|> guard (dialect == MySQL) *> A.char '#' *> lineComment
            <|> A.string "/*" *> blockComment
            <|> guard (dialect == PostgreSQL) *> A.char '$' *> dollarQuote
            <|> guard (dialect == PostgreSQL) *> A.asciiCI "E'" *> stringLiteral '\'' True
            <|> A.char '\'' *> stringLiteral '\'' (dialect == MySQL)
            <|> A.char '"' *> stringLiteral '"' (dialect == MySQL)
            <|> A.char '`' *> untilChar '`'
            <|> guard (dialect == SQLite) *> A.char '[' *> untilChar ']'

    lineComment = A.skipWhile (not . A.isEndOfLine)
    -- In MySQL, e.g. 1--2 is subtraction.
    dashComment = do
        next <- A.peekChar
        guard (dialect /= MySQL || maybe True isSpace next)
        lineComment

    untilChar c = A.skipWhile (/= c) *> (A.endOfInput <|> void (A.char c))
    stringLiteral quote backslashes = do
        A.skipWhile (\c -> c /= quote && not (backslashes && c == '\\'))
        A.endOfInput
            <|> (A.char quote *> A.char quote *> stringLiteral quote backslashes)
            <|> void (A.char quote)
            <|> (A.char '\\' *> (A.endOfInput <|> (A.anyChar *> stringLiteral quote backslashes)))

    -- PostgreSQL dollar-quoted strings use their opening tag verbatim.
    dollarQuote = do
        tag <- A.takeWhile (\c -> isAlphaNum c || c == '_')
        _ <- A.char '$'
        let
            end = "$" <> tag <> "$"
            go = do
                A.skipWhile (/= '$')
                A.endOfInput <|> void (A.string end) <|> (A.char '$' *> go)
        go

    blockComment = do
        A.skipWhile (\c -> c /= '*' && c /= '/')
        -- Leave unterminated comments to the database. Failing here would
        -- backtrack through each possible nesting of the remaining input.
        A.endOfInput
            <|> void (A.string "*/")
            <|> (guard (dialect == PostgreSQL) *> A.string "/*" *> blockComment *> blockComment)
            <|> (A.anyChar *> blockComment)
