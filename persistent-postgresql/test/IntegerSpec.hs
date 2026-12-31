{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

module IntegerSpec (spec) where

import PgInit

#if MIN_VERSION_bytestring(0,12,0)
import Control.Exception (evaluate)
import System.Mem (getAllocationCounter)
#endif

spec :: Spec
spec = describe "integer columns" $ do
    it "decodes both bounds of each signed type without narrowing" $ runConnAssert $ do
        rows <-
            rawSql
                ( "SELECT '-32768'::int2, '-2147483648'::int4, '-9223372036854775808'::int8 "
                    <> "UNION ALL SELECT 32767::int2, 2147483647::int4, 9223372036854775807::int8 "
                    <> "ORDER BY 1"
                )
                []
        let
            cell = Single . PersistInt64
        rows
            @== [ (cell (-32768), cell (-2147483648), cell minBound)
                , (cell 32767, cell 2147483647, cell maxBound)
                ]
    it "distinguishes zero, a null field and null array elements" $ runConnAssert $ do
        rows <- rawSql "SELECT 0::int4, NULL::int8, ARRAY[-1, NULL, 1]::int2[]" []
        rows
            @== [
                    ( Single (PersistInt64 0)
                    , Single PersistNull
                    , Single (PersistList [PersistInt64 (-1), PersistNull, PersistInt64 1])
                    )
                ]
#if MIN_VERSION_bytestring(0,12,0)
    it "bounds allocation per bigint over a boolean control" $ runConnAssert $ do
        let
            measure :: (MonadIO m) => Text -> PersistValue -> SqlPersistT m Int64
            measure expr expected = do
                countBefore <- liftIO getAllocationCounter
                rows <- rawSql ("SELECT " <> expr <> " FROM generate_series(1,1024)") []
                correct <- liftIO $ evaluate (all (== Single expected) rows)
                countAfter <- liftIO getAllocationCounter
                correct @== True
                length rows @== 1024
                pure (countBefore - countAfter)
        -- Subtract the common cost of streaming and decoding 1,024 rows.
        -- The old converter added about 976 bytes per non-null bigint.
        control <- measure "TRUE" (PersistBool True)
        actual <- measure "123456789::int8" (PersistInt64 123456789)
        (actual - control) `shouldSatisfy` (< 640 * 1024)
#endif
