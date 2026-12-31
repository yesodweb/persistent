{-# LANGUAGE OverloadedStrings #-}

module TimestampSpec (spec) where

import Data.Time (UTCTime (..), fromGregorian)
import PgInit

spec :: Spec
spec = describe "PostgreSQL timestamps" $ do
    it "preserves every fractional width on a leap day" $ runConnAssert $ do
        let
            cases =
                [ ("", 0)
                , (".1", 0.1)
                , (".01", 0.01)
                , (".009", 0.009)
                , (".0023", 0.0023)
                , (".00001", 0.00001)
                , (".999999", 0.999999)
                ]
        rawExecute "SET LOCAL TIME ZONE 'UTC'" []
        forM_ cases $ \(fraction, seconds) -> do
            let
                value = "2000-02-29 23:59:59" <> fraction
                expected =
                    UTCTime (fromGregorian 2000 2 29) (86399 + seconds)
            rows <-
                rawSql
                    "SELECT ?::timestamp, ?::timestamptz"
                    [PersistText value, PersistText (value <> "+00")]
            rows @== [(Single expected, Single expected)]
    it "leaves non-UTC offsets to the driver and preserves nulls" $ runConnAssert $ do
        rawExecute "SET LOCAL TIME ZONE 'Asia/Kathmandu'" []
        rows <-
            rawSql
                "SELECT '2024-01-01 01:00:00+05:45'::timestamptz, NULL::timestamp, NULL::timestamptz"
                []
        let
            expected =
                UTCTime
                    (fromGregorian 2023 12 31)
                    (19 * 3600 + 15 * 60)
        rows
            @== [
                    ( Single expected
                    , Single (Nothing :: Maybe UTCTime)
                    , Single (Nothing :: Maybe UTCTime)
                    )
                ]
