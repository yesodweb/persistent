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

parseTimestampTZ :: ByteString -> Maybe UTCTime
parseTimestampTZ bytes = B.stripSuffix "+00" bytes >>= parseTimestamp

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
    , Just year <- decimal 0 4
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
    , Just fraction <- if size == 19 then Just 0 else decimal 20 (size - 20) =
        let
            seconds = hour * 3600 + minute * 60 + second
            micros = fraction * 10 ^ (26 - size)
            picos = toInteger seconds * 1000000000000 + toInteger micros * 1000000
         in
            Just (UTCTime date (picosecondsToDiffTime picos))
    | otherwise = Nothing
  where
    size = B.length bytes
    at = B.index bytes

    -- Subtract the contribution of both ASCII zeroes in one step.
    zeroPair = 11 * ord '0'
    twoDigits a b
        | isDigit a, isDigit b = Just (10 * ord a + ord b - zeroPair)
        | otherwise = Nothing

    -- readInt accepts a sign, so also require a digit at the start.
    decimal :: Int -> Int -> Maybe Int
    decimal start width
        | isDigit (at start)
        , Just (n, rest) <- B.readInt (B.take width (B.drop start bytes))
        , B.null rest =
            Just n
        | otherwise = Nothing
