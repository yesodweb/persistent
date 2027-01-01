{-# LANGUAGE OverloadedStrings #-}

-- | Fast paths for PostgreSQL's default ISO output. Decline everything
-- else so postgresql-simple can handle the full range of formats.
module Database.Persist.Postgresql.Internal.Timestamp
    ( parseTimestamp
    , parseTimestampTZ
    ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as B
import Data.Char (isDigit, ord)
import Data.Time (UTCTime (..), fromGregorianValid, picosecondsToDiffTime)

-- Share this literal even when the caller builds without optimization.
utcSuffix :: ByteString
utcSuffix = "+00"

parseTimestampTZ :: ByteString -> Maybe UTCTime
parseTimestampTZ bytes = B.stripSuffix utcSuffix bytes >>= parseTimestamp

-- | Parse YYYY-MM-DD HH:MM:SS[.ffffff]. Persistent interprets a timestamp
-- without a time zone as UTC. PostgreSQL emits at most six decimal places.
parseTimestamp :: ByteString -> Maybe UTCTime
parseTimestamp bytes
    -- Check the fixed width before indexing any component.
    | size == 19 || (size >= 21 && size <= 26 && at 19 == '.')
    , '-' <- at 4
    , '-' <- at 7
    , ' ' <- at 10
    , ':' <- at 13
    , ':' <- at 16
    , Just year <- decimal (B.take 4 bytes)
    , year > 0
    , Just month <- twoDigits (at 5) (at 6)
    , Just day <- twoDigits (at 8) (at 9)
    , Just date <- fromGregorianValid (toInteger year) month day
    , Just hour <- twoDigits (at 11) (at 12)
    , hour < 24
    , Just minute <- twoDigits (at 14) (at 15)
    , minute < 60
    , Just second <- twoDigits (at 17) (at 18)
    , second < 60
    , Just fraction <- if size == 19 then Just 0 else decimal (B.drop 20 bytes) =
        let
            seconds = hour * 3600 + minute * 60 + second
            picos
                | size == 19 = whole
                | otherwise = whole + toInteger fraction * scale
            whole = toInteger seconds * 1000000000000
            -- Convert the one to six fractional digits directly to
            -- picoseconds. Avoid computing a power for every value.
            scale = case size of
                26 -> 1000000
                25 -> 10000000
                24 -> 100000000
                23 -> 1000000000
                22 -> 10000000000
                _ -> 100000000000
         in
            Just (UTCTime date (picosecondsToDiffTime picos))
    | otherwise = Nothing
  where
    size = B.length bytes
    at = B.index bytes

-- A successful readInt guarantees a nonempty slice. Reject signs.
decimal :: ByteString -> Maybe Int
decimal part
    | Just (n, rest) <- B.readInt part
    , B.null rest
    , isDigit (B.head part) =
        Just n
    | otherwise = Nothing

-- Subtract the contribution of both ASCII zeroes in one step.
zeroPair :: Int
zeroPair = 11 * ord '0'

twoDigits :: Char -> Char -> Maybe Int
twoDigits a b
    | isDigit a, isDigit b = Just (10 * ord a + ord b - zeroPair)
    | otherwise = Nothing
