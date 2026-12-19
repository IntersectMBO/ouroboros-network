module Main (main) where

import Test.Tasty

import Test.Mux qualified (tests)
import Test.Mux.Burst qualified (tests)
import Test.Mux.Floor qualified (tests)
import Test.Mux.FloorBucket qualified (tests)
import Test.Mux.IngressMemory qualified (tests)
import Test.Mux.Timeout qualified (tests)
import Test.Mux.WriteLock qualified (tests)

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup "mux"
    [ -- network logic
      Test.Mux.tests
    , Test.Mux.Floor.tests
    , Test.Mux.FloorBucket.tests
    , Test.Mux.Burst.tests
    , Test.Mux.WriteLock.tests
    , Test.Mux.IngressMemory.tests
    , Test.Mux.Timeout.tests
    ]
