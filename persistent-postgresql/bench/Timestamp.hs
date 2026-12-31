{-# LANGUAGE OverloadedStrings #-}

-- Run with cabal bench persistent-postgresql:bench:timestamp-allocations -O2.
-- This compiles the private parser directly and needs no database.
module Main where

import Control.Exception (evaluate)
import Control.Monad (unless)
import Data.ByteString (ByteString)
import Data.Int (Int64)
import Data.Time
import qualified Database.Persist.Postgresql.Internal.Timestamp as Fast
import qualified Database.PostgreSQL.Simple.Time as PG
import System.Mem (getAllocationCounter)

type Parser = ByteString -> Maybe UTCTime

-- Keep each call independent, including the warmup. Comparing with a known
-- result forces both the calendar date and the fractional seconds.
{-# NOINLINE measure #-}
measure :: Parser -> ByteString -> IO Int64
measure parse input = do
    let
        expected = UTCTime (fromGregorian 2024 2 29) 45296.123456
    before <- getAllocationCounter
    correct <- evaluate (parse input == Just expected)
    after <- getAllocationCounter
    unless correct $ fail "unexpected timestamp"
    pure (before - after)

compareParsers :: String -> ByteString -> Parser -> Parser -> IO ()
compareParsers label input driver fast = do
    _ <- measure driver input
    _ <- measure fast input
    baseline <- measure driver input
    actual <- measure fast input
    putStrLn $
        unwords
            [label, "driver", show baseline, "bytes, fast path", show actual, "bytes"]
    unless (actual < baseline) $ fail "timestamp allocation regression"

main :: IO ()
main = do
    let
        value = "2024-02-29 12:34:56.123456"
        asMaybe = either (const Nothing) Just
    compareParsers
        "timestamp"
        value
        (fmap (localTimeToUTC utc) . asMaybe . PG.parseLocalTime)
        Fast.parseTimestamp
    compareParsers
        "timestamptz"
        (value <> "+00")
        (asMaybe . PG.parseUTCTime)
        Fast.parseTimestampTZ
