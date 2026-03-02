{-# LANGUAGE BangPatterns #-}

module Data.HashTable.Internal.Common
  ( Entry(..)
  , isEntry
  , isEmpty
  , isTombstone
  , hashAtSlot
  , ceilLog2
  , newEntryArray
  ) where

import Data.Bits ((.&.))
import Control.Monad.Primitive (PrimMonad, PrimState)
import Data.Hashable (Hashable, hashWithSalt)
import Data.Primitive.Array (MutableArray, newArray)

-- | Entry in a hash table slot.
data Entry k v
  = Empty
  | Tombstone
  | Entry !k !v

{-# INLINE isEntry #-}
isEntry :: Entry k v -> Bool
isEntry (Entry _ _) = True
isEntry _           = False

{-# INLINE isEmpty #-}
isEmpty :: Entry k v -> Bool
isEmpty Empty = True
isEmpty _     = False

{-# INLINE isTombstone #-}
isTombstone :: Entry k v -> Bool
isTombstone Tombstone = True
isTombstone _         = False

-- | Compute a hash for a key at a given (level, probe) pair.
-- Uses hashWithSalt with a deterministic salt derived from level and probe index,
-- returning a non-negative value modded to the given table size.
{-# INLINE hashAtSlot #-}
hashAtSlot :: Hashable k => k -> Int -> Int -> Int -> Int
hashAtSlot key level probe tableSize =
  let !salt = level * 0x517cc1b727220a95 + probe * 0x6c62272e07bb0142
      !h = hashWithSalt salt key
      -- Make non-negative: clear the sign bit
      !h' = h .&. maxBound
  in h' `rem` tableSize

{-# INLINE ceilLog2 #-}
ceilLog2 :: Int -> Int
ceilLog2 n
  | n <= 1    = 0
  | otherwise = go 0 1
  where
    go !acc !x
      | x >= n    = acc
      | otherwise = go (acc + 1) (x * 2)

-- | Allocate a new array of the given size filled with Empty entries.
{-# INLINE newEntryArray #-}
newEntryArray :: PrimMonad m => Int -> m (MutableArray (PrimState m) (Entry k v))
newEntryArray sz = newArray sz Empty
