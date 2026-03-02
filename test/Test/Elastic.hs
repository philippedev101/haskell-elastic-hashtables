{-# LANGUAGE ScopedTypeVariables #-}

module Test.Elastic (tests) where

import Prelude hiding (lookup)
import Control.Monad (forM_)
import Control.Monad.ST (stToIO)
import Data.STRef (newSTRef, readSTRef, modifySTRef')
import Data.List (nubBy)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@=?))
import Test.Tasty.QuickCheck (testProperty, (==>), ioProperty)
import qualified Data.Map.Strict as Map

import qualified Data.HashTable.ST.Elastic as E

tests :: TestTree
tests = testGroup "ElasticHashTable"
  [ unitTests
  , propertyTests
  ]

unitTests :: TestTree
unitTests = testGroup "Unit"
  [ testCase "empty table" $ do
      s <- stToIO $ do
        ht <- E.new 0.2 64
        E.size ht
      s @=? 0

  , testCase "insert and lookup" $ do
      r <- stToIO $ do
        ht <- E.new 0.2 64
        E.insert ht "hello" (42 :: Int)
        E.lookup ht "hello"
      r @=? Just 42

  , testCase "lookup missing key" $ do
      r <- stToIO $ do
        ht <- E.new 0.2 64
        E.insert ht "hello" (42 :: Int)
        E.lookup ht "world"
      r @=? Nothing

  , testCase "update existing key" $ do
      r <- stToIO $ do
        ht <- E.new 0.2 64
        E.insert ht "k" (1 :: Int)
        E.insert ht "k" 2
        E.lookup ht "k"
      r @=? Just 2

  , testCase "delete" $ do
      (r1, r2, s) <- stToIO $ do
        ht <- E.new 0.2 64
        E.insert ht "a" (1 :: Int)
        E.insert ht "b" 2
        E.delete ht "a"
        a <- E.lookup ht "a"
        b <- E.lookup ht "b"
        sz <- E.size ht
        return (a, b, sz)
      r1 @=? Nothing
      r2 @=? Just 2
      s @=? 1

  , testCase "delete non-existent key" $ do
      s <- stToIO $ do
        ht <- E.new 0.2 64
        E.insert ht "a" (1 :: Int)
        E.delete ht "z"
        E.size ht
      s @=? 1

  , testCase "delete then re-insert" $ do
      r <- stToIO $ do
        ht <- E.new 0.2 64
        E.insert ht "k" (1 :: Int)
        E.delete ht "k"
        E.insert ht "k" 2
        E.lookup ht "k"
      r @=? Just 2

  , testCase "toList" $ do
      kvs <- stToIO $ do
        ht <- E.new 0.2 64
        E.insert ht (1 :: Int) "a"
        E.insert ht 2 "b"
        E.insert ht 3 "c"
        E.toList ht
      let m = Map.fromList kvs
      Map.size m @=? 3
      Map.lookup 1 m @=? Just "a"
      Map.lookup 2 m @=? Just "b"
      Map.lookup 3 m @=? Just "c"

  , testCase "fromList" $ do
      r <- stToIO $ do
        ht <- E.fromList 0.2 [(1 :: Int, "a"), (2, "b"), (3, "c")]
        E.lookup ht 2
      r @=? Just "b"

  , testCase "many inserts" $ do
      let n = 200
      results <- stToIO $ do
        ht <- E.new 0.1 2048
        forM_ [1..n] $ \i -> E.insert ht (i :: Int) (i * 10)
        mapM (E.lookup ht) [1..n]
      forM_ (zip [1..n] results) $ \(i, r) ->
        r @=? Just (i * 10)

  , testCase "lookup on empty table" $ do
      r <- stToIO $ do
        ht <- E.new 0.2 64
        E.lookup ht ("missing" :: String)
      r @=? (Nothing :: Maybe Int)

  , testCase "fromList empty" $ do
      (s, kvs) <- stToIO $ do
        ht <- E.fromList 0.2 ([] :: [(Int, Int)])
        s <- E.size ht
        kvs <- E.toList ht
        return (s, kvs)
      s @=? 0
      kvs @=? []

  , testCase "fromList with duplicate keys keeps last" $ do
      r <- stToIO $ do
        ht <- E.fromList 0.2 [("a", 1 :: Int), ("b", 2), ("a", 3)]
        (,) <$> E.lookup ht "a" <*> E.size ht
      r @=? (Just 3, 2)

  , testCase "toList after deletes excludes deleted" $ do
      kvs <- stToIO $ do
        ht <- E.new 0.2 64
        E.insert ht (1 :: Int) "a"
        E.insert ht 2 "b"
        E.insert ht 3 "c"
        E.delete ht 2
        E.toList ht
      let m = Map.fromList kvs
      Map.size m @=? 2
      Map.lookup 1 m @=? Just "a"
      Map.lookup 2 m @=? Nothing
      Map.lookup 3 m @=? Just "c"

  , testCase "mapM_ visits all entries" $ do
      visited <- stToIO $ do
        ht <- E.new 0.2 64
        E.insert ht (1 :: Int) (10 :: Int)
        E.insert ht 2 20
        E.insert ht 3 30
        ref <- newSTRef []
        E.mapM_ (\kv -> modifySTRef' ref (kv:)) ht
        Map.fromList <$> readSTRef ref
      Map.size visited @=? 3
      Map.lookup 1 visited @=? Just 10
      Map.lookup 2 visited @=? Just 20
      Map.lookup 3 visited @=? Just 30

  , testCase "high load factor (90%)" $ do
      let cap = 2048
          n = floor (fromIntegral cap * 0.9 :: Double)
      results <- stToIO $ do
        ht <- E.new 0.05 cap
        forM_ [1..n] $ \i -> E.insert ht (i :: Int) (i * 7)
        mapM (E.lookup ht) [1..n]
      forM_ (zip [1..n] results) $ \(i, r) ->
        r @=? Just (i * 7)

  , testCase "delete idempotent" $ do
      (r, s) <- stToIO $ do
        ht <- E.new 0.2 64
        E.insert ht "k" (1 :: Int)
        E.delete ht "k"
        E.delete ht "k"
        r <- E.lookup ht "k"
        s <- E.size ht
        return (r, s)
      r @=? Nothing
      s @=? 0
  ]

propertyTests :: TestTree
propertyTests = testGroup "Properties"
  [ testProperty "insert then lookup" $
      \(kvs :: [(Int, Int)]) ->
        length kvs < 500 ==>
          ioProperty $ do
            let deduped = Map.fromList kvs
            results <- stToIO $ do
              ht <- E.new 0.15 (max 64 (length kvs * 4))
              forM_ kvs $ \(k, v) -> E.insert ht k v
              mapM (\k -> E.lookup ht k) (Map.keys deduped)
            return $ all (\(k, r) -> r == Map.lookup k deduped)
                         (zip (Map.keys deduped) results)

  , testProperty "size tracks correctly" $
      \(kvs :: [(Int, Int)]) ->
        length kvs < 500 ==>
          ioProperty $ do
            let deduped = Map.fromList kvs
            s <- stToIO $ do
              ht <- E.new 0.15 (max 64 (length kvs * 4))
              forM_ kvs $ \(k, v) -> E.insert ht k v
              E.size ht
            return $ s == Map.size deduped

  , testProperty "interleaved insert/delete/lookup" $
      \(ops :: [(Bool, Int, Int)]) ->
        length ops < 300 ==>
          ioProperty $ do
            let cap = max 64 (length ops * 4)
                applyOps _ht ref [] = return ref
                applyOps ht ref ((isIns, k, v):rest)
                  | isIns     = do E.insert ht k v; applyOps ht (Map.insert k v ref) rest
                  | otherwise = do E.delete ht k;   applyOps ht (Map.delete k ref) rest
            (htResult, refResult) <- stToIO $ do
              ht <- E.new 0.15 cap
              finalRef <- applyOps ht Map.empty ops
              htList <- E.toList ht
              return (Map.fromList htList, finalRef)
            return $ htResult == refResult

  , testProperty "delete removes entries" $
      \(keys :: [Int]) ->
        let ukeys = take 100 $ nubBy (==) keys
            (toDelete, toKeep) = splitAt (length ukeys `div` 2) ukeys
        in length ukeys > 1 ==>
          ioProperty $ do
            results <- stToIO $ do
              ht <- E.new 0.15 (max 64 (length ukeys * 4))
              forM_ ukeys $ \k -> E.insert ht k (k * 10)
              forM_ toDelete $ \k -> E.delete ht k
              mapM (\k -> do r <- E.lookup ht k; return (k, r)) ukeys
            return $
              all (\(_, r) -> r == Nothing)
                  (filter (\(k, _) -> k `elem` toDelete) results) &&
              all (\(k, r) -> r == Just (k * 10))
                  (filter (\(k, _) -> k `elem` toKeep) results)
  ]
