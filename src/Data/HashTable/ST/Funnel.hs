{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE RankNTypes #-}

-- | FunnelHashTable: open-addressing hash table with O(log²(1/δ)) worst-case probes.
--
-- Based on the funnel structure from "Optimal Bounds for Open Addressing
-- Without Reordering" (Farach-Colton, Krapivin, Kuszmaul, 2025).
module Data.HashTable.ST.Funnel
  ( HashTable
  , new
  , insert
  , lookup
  , delete
  , size
  , foldM
  , mapM_
  , toList
  , fromList
  ) where

import Prelude hiding (lookup, mapM_)
import Control.Monad (forM_)
import Control.Monad.ST (ST)
import Data.Hashable (Hashable)

import qualified Data.HashTable.Internal.Funnel as I

-- | A mutable hash table in the 'ST' monad.
type HashTable s k v = I.HashTable_ s k v

-- | Create a new hash table.
--
-- @delta@ is the slack parameter (0 < δ < 1). The table supports
-- approximately @(1-δ) * capacity@ insertions before overflow areas fill up.
new :: Double -> Int -> ST s (HashTable s k v)
new = I.new_

-- | Insert a key-value pair. If the key already exists, update the value.
insert :: Hashable k => HashTable s k v -> k -> v -> ST s ()
insert = I.insert_

-- | Look up the value associated with a key.
lookup :: Hashable k => HashTable s k v -> k -> ST s (Maybe v)
lookup = I.lookup_

-- | Delete a key from the table. No-op if the key doesn't exist.
delete :: Hashable k => HashTable s k v -> k -> ST s ()
delete = I.delete_

-- | Return the number of entries in the table.
size :: HashTable s k v -> ST s Int
size = I.size_

-- | Strict left fold over all key-value pairs.
foldM :: (a -> (k, v) -> ST s a) -> a -> HashTable s k v -> ST s a
foldM = I.foldM_

-- | Map a monadic action over all key-value pairs.
mapM_ :: ((k, v) -> ST s b) -> HashTable s k v -> ST s ()
mapM_ f ht = I.foldM_ (\() kv -> f kv >> return ()) () ht

-- | Convert the table to a list of key-value pairs.
toList :: HashTable s k v -> ST s [(k, v)]
toList = I.toList_

-- | Create a table from a list of key-value pairs.
fromList :: Hashable k => Double -> [(k, v)] -> ST s (HashTable s k v)
fromList delta kvs = do
  let !n = max 16 (ceiling (fromIntegral (length kvs) / (1.0 - delta) :: Double))
  ht <- new delta n
  forM_ kvs (\(k, v) -> insert ht k v)
  return ht
