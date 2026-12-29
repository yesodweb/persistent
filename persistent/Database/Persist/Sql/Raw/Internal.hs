-- | Internal helpers for handling SQL placeholders. Changes to this module
-- are not reflected in the major version of the package.
--
-- @since 2.18.1.1
module Database.Persist.Sql.Raw.Internal
    ( substituteEntityPlaceholders
    , substituteEntityPlaceholdersWith
    , escapePostgresqlPlaceholders
    , escapePostgresqlPlaceholdersWith
    , renderFragments
    , escapeQuestionMarks
    , Fragment (..)
    , SqlDialect (..)
    , getSqlDialect
    , setSqlDialect
    , needsSqlMode
    , placeholderFragments
    , questionMarkFragments
    , fragments
    ) where

import Control.Applicative ((<|>))
import Control.Monad (guard, void, when)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Reader (MonadReader)
import qualified Data.Attoparsec.Text as A
import Data.Char (isAlphaNum, isControl, isDigit, isSpace)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vault.Strict as Vault
import Database.Persist.Class.PersistStore (BackendCompatible)
import Database.Persist.SqlBackend
    ( SqlBackend
    , getConnVault
    , getRDBMS
    , modifyConnVault
    )
import System.IO.Unsafe (unsafePerformIO)

-- | Expand only as many unquoted @??@s as the result type requires. Any
-- remaining @??@s may be escaped operators for the database driver.
substituteEntityPlaceholders :: [Text] -> Text -> Text
substituteEntityPlaceholders = substituteEntityPlaceholdersWith (PostgreSQL True)

-- | Expand entity selections using the connection's quoting and comment rules.
--
-- @since 2.18.1.2
substituteEntityPlaceholdersWith :: SqlDialect -> [Text] -> Text -> Text
substituteEntityPlaceholdersWith _ [] sql = sql
substituteEntityPlaceholdersWith dialect columns sql =
    renderFragments id columns (placeholderFragments dialect sql)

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
escapePostgresqlPlaceholders = escapePostgresqlPlaceholdersWith (PostgreSQL True)

-- | Escape literal question marks using the current PostgreSQL string mode.
--
-- @since 2.18.1.2
escapePostgresqlPlaceholdersWith :: SqlDialect -> Text -> Text
escapePostgresqlPlaceholdersWith dialect sql
    | not (T.any (== '?') sql) = sql
    | plainQuestionMarks dialect sql = sql
    | otherwise = T.concat $ map escape (questionMarkFragments dialect sql)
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
data SqlDialect
    = PostgreSQL {standardConformingStrings :: Bool}
    | SQLite
    | MySQL {noBackslashEscapes :: Bool, ansiQuotes :: Bool}
    | Other
    deriving (Eq)

-- Connections can change their quoting rules after a statement is cached.
-- Keep a way to read the current settings alongside the connection.
dialectKey :: Vault.Key (IO SqlDialect)
dialectKey = unsafePerformIO Vault.newKey
{-# NOINLINE dialectKey #-}

-- | Register a backend action to read the current session's quoting rules.
--
-- @since 2.18.1.2
setSqlDialect :: IO SqlDialect -> SqlBackend -> SqlBackend
setSqlDialect = modifyConnVault . Vault.insert dialectKey

-- | Choose the dialect for the supplied SQL text fragments. The default
-- rules suffice unless backslash handling could affect a question mark.
--
-- @since 2.18.1.2
getSqlDialect
    :: (MonadIO m, MonadReader backend m, BackendCompatible SqlBackend backend)
    => [Text] -> m SqlDialect
getSqlDialect sql = do
    backend <- getRDBMS
    readDialect <- Vault.lookup dialectKey <$> getConnVault
    let
        standard = case backend of
            "postgresql" -> PostgreSQL True
            "sqlite" -> SQLite
            "mysql" -> MySQL False False
            _ -> Other
    case readDialect of
        Just action | needsSqlMode standard sql -> liftIO action
        _ -> pure standard

-- | Check whether the session's backslash rules can affect placeholders.
-- On MySQL even a mode lookup can clear SHOW WARNINGS, so exclude comments
-- and backtick identifiers before consulting the connection.
--
-- @since 2.18.1.2
needsSqlMode :: SqlDialect -> [Text] -> Bool
needsSqlMode dialect sql =
    any hasEscape sql && any (T.any (== '?')) sql && case dialect of
        MySQL{} -> any escapedString (fragments dialect (T.concat sql))
        _ -> True
  where
    hasEscape s = T.isInfixOf "\\'" s || T.isInfixOf "\\\"" s
    escapedString (Verbatim s)
        | "'" `T.isPrefixOf` s = "\\'" `T.isInfixOf` s
        | "\"" `T.isPrefixOf` s = "\\\"" `T.isInfixOf` s
    escapedString _ = False

-- | Most parameterized queries contain only plain question marks. Avoid
-- building one fragment per column name, punctuation mark, etc. when we
-- can pass the original SQL through as a single chunk.
-- Only question marks are classified here. Use 'fragments' for callers
-- that need to distinguish quoted names, keywords or comments.
--
-- @since 2.18.1.2
placeholderFragments :: SqlDialect -> Text -> [Fragment]
placeholderFragments dialect sql
    | plainQuestionMarks dialect sql = [Plain sql]
    | otherwise = questionMarkFragments dialect sql

{-# INLINE plainQuestionMarks #-}
plainQuestionMarks :: SqlDialect -> Text -> Bool
plainQuestionMarks dialect sql = case T.foldl' check Outside sql of
    NeedsSplit -> False
    _ -> True
  where
    check state '?' | not (plain state) = NeedsSplit
    check state c = advance dialect state c

-- | Isolate runs of question marks for the quasiquoters. All other
-- characters can pass through unchanged regardless of quoting. When a
-- decision needs more context, let the full parser handle the statement.
--
-- @since 2.18.1.2
questionMarkFragments :: SqlDialect -> Text -> [Fragment]
questionMarkFragments dialect sql = go Outside [] sql
  where
    go state acc input
        | T.null input = reverse acc
        | T.null rest = reverse (Plain input : acc)
        -- A plain marker ends a token, so the remaining SQL can be
        -- parsed independently. Inside a quote we need its opening too.
        | Unknown <- here, Outside <- state = reverse acc ++ fragments dialect input
        | Unknown <- here = fragments dialect sql
        | otherwise = go (advance dialect here '?') (token : Plain before : acc) after
      where
        (before, rest) = T.break (== '?') input
        here = T.foldl' (advance dialect) state before
        (marks, suffix) = T.span (== '?') rest
        (digits, after)
            | dialect == SQLite = T.span isDigit suffix
            | otherwise = ("", suffix)
        token
            | plain here = Plain (marks <> digits)
            | otherwise = Verbatim (marks <> digits)

-- A dash or slash followed by a question mark cannot start a comment.
-- MySQL also treats --? as subtraction.
plain :: ScanState -> Bool
plain Outside = True
plain Dash = True
plain MySQLDashes = True
plain Slash = True
plain _ = False

-- Defer dollar quotes, backslash escapes, nested comments and executable
-- comments to the full parser. 'Unknown' becomes 'NeedsSplit' only if
-- another question mark follows, so a trailing comment costs no fragments.
data ScanState
    = Outside
    | Dash
    | MySQLDashes
    | Slash
    | SingleQuote
    | DoubleQuote
    | Backtick
    | Bracket
    | LineComment
    | BlockComment
    | BlockSlash
    | Star
    | Unknown
    | NeedsSplit

-- Inline into the Text fold so that each character stays unboxed.
{-# INLINE advance #-}
advance :: SqlDialect -> ScanState -> Char -> ScanState
advance dialect = step
  where
    postgres = isPostgres dialect
    mysql = isMySQL dialect

    outside c = case c of
        '\'' -> SingleQuote
        '"' -> DoubleQuote
        '`' | backtickNames dialect -> Backtick
        '[' | dialect == SQLite -> Bracket
        '$' | postgres -> Unknown
        '#' | mysql -> LineComment
        '-' -> Dash
        '/' -> Slash
        _ -> Outside

    -- Doubled delimiters leave and immediately re-enter the same state.
    step Outside c = outside c
    step Dash '-' | mysql = MySQLDashes
    step Dash '-' = LineComment
    step Dash c = outside c
    step MySQLDashes '-' = MySQLDashes
    step MySQLDashes '\n' = Outside
    step MySQLDashes c
        | startsMySQLComment c = LineComment
        | otherwise = outside c
    step Slash '*' = BlockComment
    step Slash c = outside c
    step SingleQuote '\'' = Outside
    step SingleQuote '\\' = Unknown
    step DoubleQuote '"' = Outside
    step DoubleQuote '\\' | mysql = Unknown
    step Backtick '`' = Outside
    step Bracket ']' = Outside
    step LineComment '\n' = Outside
    step LineComment '\r' | postgres = Outside
    step Star '/' = Outside
    step Star '*' = Star
    step Star _ = BlockComment
    step BlockComment '*' = Star
    step BlockComment '/' | postgres = BlockSlash
    step BlockSlash '*' = Unknown
    step BlockSlash '/' = BlockSlash
    step BlockSlash _ = BlockComment
    step BlockComment '!' | mysql = Unknown
    step state _ = state

isPostgres, isMySQL, backtickNames :: SqlDialect -> Bool
isPostgres PostgreSQL{} = True
isPostgres Other = True
isPostgres _ = False
isMySQL MySQL{} = True
isMySQL _ = False
backtickNames PostgreSQL{} = False
backtickNames _ = True

startsMySQLComment :: Char -> Bool
startsMySQLComment c = isSpace c || isControl c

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
    postgres = isPostgres dialect
    mysql = isMySQL dialect
    usesBackslashes quote = case dialect of
        PostgreSQL standard -> quote == '\'' && not standard
        MySQL noEscapes ansi -> not noEscapes && (quote == '\'' || not ansi)
        _ -> False

    fragment =
        Verbatim . fst <$> A.match quoted
            <|> Plain . fst <$> A.match questionMarks
            <|> Plain <$> A.takeWhile1 isIdentifier
            <|> Plain <$> A.takeWhile1 isPunctuation
            <|> Plain . T.singleton <$> A.anyChar
    -- Keep identifiers together so the last letter of a word cannot
    -- introduce an E'...' string, or a '$' inside it start a dollar quote.
    -- PostgreSQL accepts any non-ASCII byte in an identifier or dollar tag.
    isIdentifier c = isAlphaNum c || c == '_' || c == '$' || (postgres && c >= '\x80')
    isPunctuation c =
        not
            ( isIdentifier c
                || c `elem` ("?'\"`-/" :: String)
                || (dialect == SQLite && c == '[')
                || (mysql && c == '#')
            )

    -- A SQLite parameter can include a decimal index. Keep the index with
    -- the question mark so a quasiquote can quote the whole token.
    questionMarks = do
        _ <- A.takeWhile1 (== '?')
        when (dialect == SQLite) (A.skipWhile isDigit)

    quoted =
        A.string "--" *> dashComment
            <|> guard mysql *> A.char '#' *> lineComment
            -- The body of a MySQL executable comment is SQL. Leave the
            -- version check to the server, just as for a direct query.
            <|> guard mysql *> A.string "/*!" *> A.skipWhile isDigit
            <|> A.string "/*" *> blockComment
            <|> guard postgres *> A.char '$' *> dollarQuote
            <|> guard postgres *> A.asciiCI "E'" *> escapeString
            <|> A.char '\'' *> stringLiteral '\'' (usesBackslashes '\'')
            <|> A.char '"' *> stringLiteral '"' (usesBackslashes '"')
            <|> guard (backtickNames dialect) *> A.char '`' *> untilChar '`'
            <|> guard (dialect == SQLite) *> A.char '[' *> untilChar ']'

    -- A bare carriage return only ends a line comment in PostgreSQL.
    lineComment = A.skipWhile (\c -> c /= '\n' && (not postgres || c /= '\r'))
    -- In MySQL, e.g. 1--2 is subtraction.
    dashComment = do
        next <- A.peekChar
        guard (not mysql || maybe True startsMySQLComment next)
        lineComment

    -- PostgreSQL carries the E prefix across string continuations. There
    -- must be a newline between the quotes, possibly after a line comment.
    escapeString =
        stringLiteral '\'' True *> A.skipMany (continuation *> stringLiteral '\'' True)
    continuation = do
        A.skipWhile (\c -> isSpace c && not (A.isEndOfLine c))
        A.option () (A.string "--" *> lineComment)
        _ <- A.satisfy A.isEndOfLine
        A.skipSpace
        A.skipMany (A.string "--" *> lineComment *> A.skipSpace)
        A.char '\''

    untilChar c = A.skipWhile (/= c) *> (A.endOfInput <|> void (A.char c))
    stringLiteral quote backslashes = do
        A.skipWhile (\c -> c /= quote && not (backslashes && c == '\\'))
        A.endOfInput
            <|> (A.char quote *> A.char quote *> stringLiteral quote backslashes)
            <|> void (A.char quote)
            <|> (A.char '\\' *> (A.endOfInput <|> (A.anyChar *> stringLiteral quote backslashes)))

    -- PostgreSQL dollar-quoted strings use their opening tag verbatim.
    dollarQuote = do
        tag <- A.takeWhile (\c -> isIdentifier c && c /= '$')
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
            <|> (guard postgres *> A.string "/*" *> blockComment *> blockComment)
            <|> (A.anyChar *> blockComment)
