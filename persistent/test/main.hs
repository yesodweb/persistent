module Main where

import Test.Hspec

import qualified Database.Persist.ClassSpec as ClassSpec
import qualified Database.Persist.PersistValueSpec as PersistValueSpec
import qualified Database.Persist.QuasiSpec as QuasiSpec
import qualified Database.Persist.THSpec as THSpec
import qualified Database.Persist.Sql.RawSpec as RawSpec

main :: IO ()
main = hspec $ do
    describe "Database" $ describe "Persist" $ do
        THSpec.spec
        QuasiSpec.spec
        QuasiSpec.warningSpecs
        ClassSpec.spec
        PersistValueSpec.spec
        describe "Sql" $ do
            describe "RawSpec" $ do
                RawSpec.spec
