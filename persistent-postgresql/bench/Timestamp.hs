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
measure :: UTCTime -> Parser -> ByteString -> IO Int64
measure expected parse input = do
    before <- getAllocationCounter
    correct <- evaluate (parse input == Just expected)
    after <- getAllocationCounter
    unless correct $ fail "unexpected timestamp"
    pure (before - after)

compareParsers :: UTCTime -> String -> ByteString -> Parser -> Parser -> IO ()
compareParsers expected label input driver fast = do
    _ <- measure expected driver input
    _ <- measure expected fast input
    baseline <- measure expected driver input
    actual <- measure expected fast input
    putStrLn $
        unwords
            [ label
            , show input
            , "driver"
            , show baseline
            , "bytes, fast path"
            , show actual
            , "bytes"
            ]
    unless (actual < baseline) $ fail "timestamp allocation regression"

main :: IO ()
main =
    mapM_
        check
        [ ("", 45296)
        , (".1", 45296.1)
        , (".01", 45296.01)
        , (".123", 45296.123)
        , (".2345", 45296.2345)
        , (".00102", 45296.00102)
        , (".123456", 45296.123456)
        ]
  where
    check (suffix, seconds) = do
        let
            expected = UTCTime (fromGregorian 2024 2 29) seconds
            value = "2024-02-29 12:34:56" <> suffix
            asMaybe = either (const Nothing) Just
        compareParsers
            expected
            "timestamp"
            value
            (fmap (localTimeToUTC utc) . asMaybe . PG.parseLocalTime)
            Fast.parseTimestamp
        compareParsers
            expected
            "timestamptz"
            (value <> "+00")
            (asMaybe . PG.parseUTCTime)
            Fast.parseTimestampTZ
