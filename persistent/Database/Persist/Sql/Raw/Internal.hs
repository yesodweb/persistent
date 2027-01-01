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
import Data.Char (isAlphaNum)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T

-- | Expand only as many unquoted @??@s as the result type requires. Any
-- remaining @??@s may be escaped operators for the database driver.
substituteEntityPlaceholders :: [Text] -> Text -> Text
substituteEntityPlaceholders [] sql = sql
substituteEntityPlaceholders columns sql = T.concat $ go columns parts
  where
    parts = fromMaybe [Plain sql] (specialFragments sql)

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
    | Just parts <- specialFragments sql = T.concat $ map escape parts
    | otherwise = sql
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

-- A strict fold keeps ordinary binds allocation-free per character even
-- with text-1.x. Bound each fold so an early quoted marker can hand off
-- to the parser without scanning the rest of a large literal first.
-- The state carries across slices, including partial comment delimiters.
specialFragments :: Text -> Maybe [Fragment]
specialFragments sql = go Outside sql
  where
    go state input = case T.splitAt 8192 input of
        (prefix, rest) -> case T.foldl' check state prefix of
            NeedsSplit -> Just (questionMarkFragments sql)
            NeedsParser -> Just (fragments sql)
            next
                | T.null rest -> Nothing
                | otherwise -> go next rest

    check Unknown '?' = NeedsParser
    check NeedsParser '?' = NeedsParser
    check state '?' | not (plain state) = NeedsSplit
    check state c = advance state c

-- Keep each run of punctuation or quoted text in a single fragment.
questionMarkFragments :: Text -> [Fragment]
questionMarkFragments sql = go Outside [] sql
  where
    go state acc input
        | T.null rest = reverse (Plain input : acc)
        -- A plain marker ends a token. Inside a quote the parser needs
        -- the opening delimiter too.
        | Unknown <- here, Outside <- state = reverse acc ++ fragments input
        | Unknown <- here = fragments sql
        | otherwise = go end (token : Plain before : acc) after
      where
        (before, rest) = T.breakOn "?" input
        here = T.foldl' advance state before
        -- All marks up to the next delimiter are still quoted.
        -- Keep unquoted punctuation together for IN lists and VALUES.
        (chunk, after) = case advance here '?' of
            SingleQuote -> T.breakOn "'" rest
            DoubleQuote -> T.breakOn "\"" rest
            Backtick -> T.breakOn "`" rest
            LineComment -> T.break A.isEndOfLine rest
            BlockComment -> T.breakOn "*/" rest
            _ -> T.span isPunctuation rest
        -- Notice backslashes and nested comments before deciding how
        -- to handle a later marker. Plain punctuation ends outside.
        end
            | plain here = Outside
            | otherwise = T.foldl' advance here chunk
        token = if plain here then Plain chunk else Quoted chunk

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
    | NeedsParser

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

-- Keep identifiers together so the last letter of a word cannot
-- introduce an E'...' string, or a '$' inside it start a dollar quote.
isIdentifier :: Char -> Bool
isIdentifier c = isAlphaNum c || c == '_' || c == '$'

isPunctuation :: Char -> Bool
isPunctuation c = case c of
    '\'' -> False
    '"' -> False
    '`' -> False
    '-' -> False
    '/' -> False
    -- Most characters in bind lists need no identifier check.
    '?' -> True
    ',' -> True
    '(' -> True
    ')' -> True
    _ -> not (isIdentifier c)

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
