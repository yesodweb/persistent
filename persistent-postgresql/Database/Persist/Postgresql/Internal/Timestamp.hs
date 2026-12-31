{-# LANGUAGE OverloadedStrings #-}

-- | Fast paths for PostgreSQL's default ISO output. Decline everything
-- else so postgresql-simple can handle the full range of formats.
module Database.Persist.Postgresql.Internal.Timestamp
    ( parseTimestamp
    , parseTimestampTZ
    ) where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as B
import Data.Time (UTCTime (..), fromGregorianValid, picosecondsToDiffTime)

parseTimestampTZ :: ByteString -> Maybe UTCTime
parseTimestampTZ bytes = B.stripSuffix "+00" bytes >>= parseTimestamp

-- | Parse YYYY-MM-DD HH:MM:SS[.ffffff]. Persistent interprets a timestamp
-- without a time zone as UTC. PostgreSQL emits at most six decimal places.
parseTimestamp :: ByteString -> Maybe UTCTime
parseTimestamp bytes = do
    -- Check the fixed width before indexing any component.
    guard (size == 19 || (size >= 21 && size <= 26 && at 19 == '.'))
    guard
        (at 4 == '-' && at 7 == '-' && at 10 == ' ' && at 13 == ':' && at 16 == ':')
    year <- decimal 0 4
    month <- decimal 5 7
    day <- decimal 8 10
    guard (year > 0)
    date <- fromGregorianValid (toInteger year) month day
    hour <- decimal 11 13
    minute <- decimal 14 16
    second <- decimal 17 19
    guard (hour < 24 && minute < 60 && second < 60)
    micros <-
        if size == 19
            then pure 0
            else do
                fraction <- decimal 20 size
                pure (fraction * 10 ^ (26 - size))
    let
        seconds = hour * 3600 + minute * 60 + second
        picos = toInteger seconds * 1000000000000 + toInteger micros * 1000000
    pure (UTCTime date (picosecondsToDiffTime picos))
  where
    size = B.length bytes
    at = B.index bytes
    decimal :: Int -> Int -> Maybe Int
    decimal start end = go start 0
      where
        go i acc
            | i == end = Just acc
            | otherwise = do
                let
                    c = at i
                guard (c >= '0' && c <= '9')
                go (i + 1) (acc * 10 + fromEnum c - fromEnum '0')
