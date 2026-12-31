-- | Internal helpers for handling SQL placeholders. Changes to this module
-- are not reflected in the major version of the package.
--
-- @since 2.18.1.1
module Database.Persist.Sql.Raw.Internal
    ( substituteEntityPlaceholders
    , escapePostgresqlPlaceholders
    ) where

import Control.Applicative ((<|>))
import Control.Monad (void)
import qualified Data.Attoparsec.Text as A
import Data.Char (isAlphaNum, isSpace)
import Data.Text (Text)
import qualified Data.Text as T

-- | Expand only as many unquoted @??@s as the result type requires. Any
-- remaining @??@s may be escaped operators for the database driver.
substituteEntityPlaceholders :: [Text] -> Text -> Text
substituteEntityPlaceholders [] sql = sql
substituteEntityPlaceholders columns sql = T.concat $ go columns parts
  where
    parts
        | plainQuestionMarks sql = [Plain sql]
        | otherwise = questionMarkFragments sql

    go [] rest = map contents rest
    go remaining [] =
        error $
            "rawSql: missing '??' entity placeholders ("
                <> show (length remaining)
                <> " remaining)"
    go (c : cs) (Plain s : rest)
        | (before, after) <- T.breakOn "??" s
        , not (T.null after) =
            before : c : go cs (Plain (T.drop 2 after) : rest)
    go cs (part : rest) = contents part : go cs rest

-- | @postgresql-simple@ recognizes placeholders even in quoted text.
-- Escape those question marks before the driver formats the parameters.
escapePostgresqlPlaceholders :: Text -> Text
escapePostgresqlPlaceholders sql
    | not (T.any (== '?') sql) = sql
    | plainQuestionMarks sql = sql
    | otherwise = T.concat $ map escape (questionMarkFragments sql)
  where
    -- Leave existing driver escapes intact. Only a lone question mark
    -- needs to be doubled, including at the end of an odd-length run.
    escape (Quoted s)
        | T.any (== '?') s =
            T.intercalate "??" $ map (T.replace "?" "??") $ T.splitOn "??" s
    escape part = contents part

data Fragment = Plain Text | Quoted Text

contents :: Fragment -> Text
contents (Plain s) = s
contents (Quoted s) = s

-- Most queries have no question marks inside quotes or comments. The
-- strict fold uses only a fixed set of states, even for wide SELECTs.
plainQuestionMarks :: Text -> Bool
plainQuestionMarks sql = case T.foldl' check Outside sql of
    NeedsSplit -> False
    _ -> True
  where
    check state '?' | not (plain state) = NeedsSplit
    check state c = advance state c

-- If a question mark needs escaping, split only at runs of question
-- marks. Both callers leave all other characters unchanged.
questionMarkFragments :: Text -> [Fragment]
questionMarkFragments sql = go Outside [] sql
  where
    go state acc input
        | T.null rest = reverse (Plain input : acc)
        -- A plain marker ends a token. Inside a quote the parser needs
        -- the opening delimiter too.
        | Unknown <- here, Outside <- state = reverse acc ++ fragments input
        | Unknown <- here = fragments sql
        | otherwise = go (advance here '?') (token : Plain before : acc) after
      where
        (before, rest) = T.break (== '?') input
        here = T.foldl' advance state before
        -- Commas and whitespace between plain binds cannot start a quote
        -- or comment. Keep an entire IN list in one fragment.
        (marks, after) = T.span (if plain here then isBindListChar else (== '?')) rest
        token = if plain here then Plain marks else Quoted marks
    isBindListChar '?' = True
    isBindListChar ',' = True
    isBindListChar c = isSpace c

-- A dash or slash followed by a question mark cannot start a comment.
plain :: ScanState -> Bool
plain Outside = True
plain Dash = True
plain Slash = True
plain _ = False

-- Defer dollar quotes, backslash escapes and nested comments to the
-- existing parser, but only if a question mark follows them.
data ScanState
    = Outside
    | Dash
    | Slash
    | SingleQuote
    | DoubleQuote
    | Backtick
    | LineComment
    | BlockComment
    | BlockSlash
    | Star
    | Unknown
    | NeedsSplit

{-# INLINE advance #-}
advance :: ScanState -> Char -> ScanState
advance = step
  where
    outside c = case c of
        '\'' -> SingleQuote
        '"' -> DoubleQuote
        '`' -> Backtick
        '$' -> Unknown
        '-' -> Dash
        '/' -> Slash
        _ -> Outside

    -- Doubled delimiters leave and immediately re-enter the same state.
    step Outside c = outside c
    step Dash '-' = LineComment
    step Dash c = outside c
    step Slash '*' = BlockComment
    step Slash c = outside c
    step SingleQuote '\'' = Outside
    step SingleQuote '\\' = Unknown
    step DoubleQuote '"' = Outside
    step Backtick '`' = Outside
    step LineComment '\n' = Outside
    step LineComment '\r' = Outside
    step Star '/' = Outside
    step Star '*' = Star
    step Star _ = BlockComment
    step BlockComment '*' = Star
    step BlockComment '/' = BlockSlash
    step BlockSlash '*' = Unknown
    step BlockSlash '/' = BlockSlash
    step BlockSlash _ = BlockComment
    step state _ = state

-- Keep both passes on the same quote boundaries. In particular, a quote in
-- a comment or an identifier must not hide the next real placeholder.
fragments :: Text -> [Fragment]
fragments sql =
    case A.parseOnly (A.many' fragment <* A.endOfInput) sql of
        Right parts -> parts
        Left _ -> [Plain sql]
  where
    fragment =
        Quoted . fst <$> A.match quoted
            <|> Plain <$> A.takeWhile1 isIdentifier
            <|> Plain <$> A.takeWhile1 isPunctuation
            <|> Plain . T.singleton <$> A.anyChar
    -- Keep identifiers together so the last letter of a word cannot
    -- introduce an E'...' string, or a '$' inside it start a dollar quote.
    isIdentifier c = isAlphaNum c || c == '_' || c == '$'
    isPunctuation c = not (isIdentifier c || c `elem` ("'\"`-/" :: String))

    quoted =
        A.string "--" *> A.skipWhile (not . A.isEndOfLine)
            <|> A.string "/*" *> blockComment
            <|> A.char '$' *> dollarQuote
            <|> A.asciiCI "E'" *> stringLiteral True
            <|> A.char '\'' *> stringLiteral False
            <|> A.char '"' *> untilChar '"'
            <|> A.char '`' *> untilChar '`'

    untilChar c = A.skipWhile (/= c) *> (A.endOfInput <|> void (A.char c))
    stringLiteral backslashes = do
        A.skipWhile (\c -> c /= '\'' && not (backslashes && c == '\\'))
        A.endOfInput
            <|> (A.string "''" *> stringLiteral backslashes)
            <|> void (A.char '\'')
            <|> (A.char '\\' *> (A.endOfInput <|> (A.anyChar *> stringLiteral backslashes)))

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
            <|> (A.string "/*" *> blockComment *> blockComment)
            <|> (A.anyChar *> blockComment)
