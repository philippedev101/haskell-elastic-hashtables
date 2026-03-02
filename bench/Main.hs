{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main (main) where

import Prelude hiding (lookup)
import Control.DeepSeq (NFData(..))
import Control.Monad (forM_)
import Control.Monad.ST (stToIO)
import System.Random (mkStdGen, uniformR)
import Test.Tasty.Bench

import qualified Data.HashTable.IO.Funnel  as Funnel
import qualified Data.HashTable.IO.Elastic as Elastic
import qualified Data.HashTable.ST.Basic   as HB
import qualified Data.HashTable.ST.Cuckoo  as HC
import qualified Data.HashTable.ST.Linear  as HL

-- ---------------------------------------------------------------------------
-- Opaque wrapper (mutable tables can't be NFData'd)
-- ---------------------------------------------------------------------------

newtype Opaque a = Opaque a
instance NFData (Opaque a) where rnf (Opaque _) = ()

-- ---------------------------------------------------------------------------
-- Random data generation
-- ---------------------------------------------------------------------------

randomInts :: Int -> Int -> [Int]
randomInts seed n = go (mkStdGen seed) n []
  where
    go _   0 acc = acc
    go gen k acc =
      let (!v, gen') = uniformR (minBound, maxBound) gen
      in go gen' (k - 1) (v : acc)

-- ---------------------------------------------------------------------------
-- Generic benchmark builder
-- ---------------------------------------------------------------------------

benchImpl
  :: String                              -- ^ implementation name
  -> (Int -> IO ht)                      -- ^ new(capacity)
  -> (ht -> Int -> Int -> IO ())         -- ^ insert
  -> (ht -> Int -> IO (Maybe Int))       -- ^ lookup
  -> (ht -> Int -> IO ())               -- ^ delete
  -> Int                                 -- ^ N
  -> [Int]                               -- ^ keys (length >= N)
  -> [Int]                               -- ^ miss-keys (length >= N)
  -> Benchmark
benchImpl name mkNew ins lkup del n keys missKeys =
  bgroup name
    [ bench "insert" $ nfIO $ do
        ht <- mkNew (n * 2)
        forM_ (take n keys) $ \k -> ins ht k k

    , env (do
        ht <- mkNew (n * 2)
        forM_ (take n keys) $ \k -> ins ht k k
        return (Opaque ht)
      ) $ \ ~(Opaque ht) ->
        bench "lookup-hit" $ nfIO $
          mapM_ (\k -> lkup ht k) (take n keys)

    , env (do
        ht <- mkNew (n * 2)
        forM_ (take n keys) $ \k -> ins ht k k
        return (Opaque ht)
      ) $ \ ~(Opaque ht) ->
        bench "lookup-miss" $ nfIO $
          mapM_ (\k -> lkup ht k) (take n missKeys)

    , env (do
        ht <- mkNew (n * 2)
        forM_ (take n keys) $ \k -> ins ht k k
        return (Opaque ht)
      ) $ \ ~(Opaque ht) ->
        bench "delete" $ nfIO $
          mapM_ (\k -> del ht k) (take n keys)
    ]

-- ---------------------------------------------------------------------------
-- Backend wrappers
-- ---------------------------------------------------------------------------

benchBasic :: Int -> [Int] -> [Int] -> Benchmark
benchBasic = benchImpl "hashtables-basic"
  (\cap -> stToIO (HB.newSized cap))
  (\ht k v -> stToIO (HB.insert ht k v))
  (\ht k -> stToIO (HB.lookup ht k))
  (\ht k -> stToIO (HB.delete ht k))

benchCuckoo :: Int -> [Int] -> [Int] -> Benchmark
benchCuckoo = benchImpl "hashtables-cuckoo"
  (\cap -> stToIO (HC.newSized cap))
  (\ht k v -> stToIO (HC.insert ht k v))
  (\ht k -> stToIO (HC.lookup ht k))
  (\ht k -> stToIO (HC.delete ht k))

benchLinear :: Int -> [Int] -> [Int] -> Benchmark
benchLinear = benchImpl "hashtables-linear"
  (\cap -> stToIO (HL.newSized cap))
  (\ht k v -> stToIO (HL.insert ht k v))
  (\ht k -> stToIO (HL.lookup ht k))
  (\ht k -> stToIO (HL.delete ht k))

benchFunnel :: Int -> [Int] -> [Int] -> Benchmark
benchFunnel = benchImpl "elastic-funnel"
  (\cap -> Funnel.new 0.1 cap)
  Funnel.insert
  Funnel.lookup
  Funnel.delete

benchElastic :: Int -> [Int] -> [Int] -> Benchmark
benchElastic = benchImpl "elastic-elastic"
  (\cap -> Elastic.new 0.1 cap)
  Elastic.insert
  Elastic.lookup
  Elastic.delete

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = defaultMain
  [ bgroup "N=10000"  (allBackends 10000  keys10k  miss10k)
  , bgroup "N=100000" (allBackends 100000 keys100k miss100k)
  ]
  where
    !keys10k  = randomInts 42   10000
    !miss10k  = randomInts 9999 10000
    !keys100k = randomInts 42   100000
    !miss100k = randomInts 9999 100000

    allBackends n ks ms =
      [ benchBasic   n ks ms
      , benchCuckoo  n ks ms
      , benchLinear  n ks ms
      , benchFunnel  n ks ms
      , benchElastic n ks ms
      ]
