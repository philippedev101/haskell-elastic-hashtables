module Test.IO (tests) where

import Prelude hiding (lookup)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@=?))
import qualified Data.Map.Strict as Map

import qualified Data.HashTable.IO.Funnel as FIO
import qualified Data.HashTable.IO.Elastic as EIO

tests :: TestTree
tests = testGroup "IO wrappers"
  [ testGroup "Funnel IO"
    [ testCase "basic insert/lookup/delete" $ do
        ht <- FIO.new 0.2 64
        FIO.insert ht "a" (1 :: Int)
        FIO.insert ht "b" 2
        r1 <- FIO.lookup ht "a"
        r1 @=? Just 1
        FIO.delete ht "a"
        r2 <- FIO.lookup ht "a"
        r2 @=? Nothing
        s <- FIO.size ht
        s @=? 1

    , testCase "fromList and toList" $ do
        ht <- FIO.fromList 0.2 [(1 :: Int, "x"), (2, "y"), (3, "z")]
        kvs <- FIO.toList ht
        let m = Map.fromList kvs
        Map.size m @=? 3
        Map.lookup 2 m @=? Just "y"
    ]

  , testGroup "Elastic IO"
    [ testCase "basic insert/lookup/delete" $ do
        ht <- EIO.new 0.2 64
        EIO.insert ht "a" (1 :: Int)
        EIO.insert ht "b" 2
        r1 <- EIO.lookup ht "a"
        r1 @=? Just 1
        EIO.delete ht "a"
        r2 <- EIO.lookup ht "a"
        r2 @=? Nothing
        s <- EIO.size ht
        s @=? 1

    , testCase "fromList and toList" $ do
        ht <- EIO.fromList 0.2 [(1 :: Int, "x"), (2, "y"), (3, "z")]
        kvs <- EIO.toList ht
        let m = Map.fromList kvs
        Map.size m @=? 3
        Map.lookup 2 m @=? Just "y"
    ]
  ]
