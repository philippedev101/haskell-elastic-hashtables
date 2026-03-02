-- | IO convenience wrappers for 'Data.HashTable.ST.Elastic'.
module Data.HashTable.IO.Elastic
  ( HashTable
  , new
  , insert
  , lookup
  , delete
  , size
  , toList
  , fromList
  ) where

import Prelude hiding (lookup)
import Control.Monad.ST (stToIO, RealWorld)
import Data.Hashable (Hashable)

import qualified Data.HashTable.ST.Elastic as ST

-- | A mutable hash table in the 'IO' monad.
type HashTable k v = ST.HashTable RealWorld k v

new :: Double -> Int -> IO (HashTable k v)
new delta cap = stToIO (ST.new delta cap)

insert :: Hashable k => HashTable k v -> k -> v -> IO ()
insert ht k v = stToIO (ST.insert ht k v)

lookup :: Hashable k => HashTable k v -> k -> IO (Maybe v)
lookup ht k = stToIO (ST.lookup ht k)

delete :: Hashable k => HashTable k v -> k -> IO ()
delete ht k = stToIO (ST.delete ht k)

size :: HashTable k v -> IO Int
size ht = stToIO (ST.size ht)

toList :: HashTable k v -> IO [(k, v)]
toList ht = stToIO (ST.toList ht)

fromList :: Hashable k => Double -> [(k, v)] -> IO (HashTable k v)
fromList delta kvs = stToIO (ST.fromList delta kvs)
