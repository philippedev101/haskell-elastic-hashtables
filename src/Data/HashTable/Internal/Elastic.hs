{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE RecordWildCards #-}

module Data.HashTable.Internal.Elastic
  ( HashTable_(..)
  , new_
  , insert_
  , lookup_
  , delete_
  , size_
  , foldM_
  , toList_
  ) where

import Control.Monad (when)
import Control.Monad.ST (ST)
import Data.Hashable (Hashable, hashWithSalt)
import Data.Bits ((.&.), shiftR, (.|.))
import Data.Word (Word8)
import Data.Primitive.Array
  ( MutableArray, newArray, readArray, writeArray )
import Data.Primitive.ByteArray
  ( MutableByteArray, newByteArray, readByteArray, writeByteArray
  , setByteArray )
import Data.Primitive.PrimArray
  ( MutablePrimArray, newPrimArray, readPrimArray, writePrimArray )

import Data.HashTable.Internal.Common (Entry(..))

-- Metadata byte values
metaEmpty, metaTombstone :: Word8
metaEmpty     = 0x00
metaTombstone = 0x01
{-# INLINE metaEmpty #-}
{-# INLINE metaTombstone #-}

-- | Compute fingerprint from a hash: uses bits [31..25], mapped to 0x02..0xFF range.
{-# INLINE fingerprint #-}
fingerprint :: Int -> Word8
fingerprint h =
  let !top7 = fromIntegral ((h `shiftR` 25) .&. 0x7F) :: Word8
  in top7 .|. 0x02

-- | Compute a single hash for all derivations.
{-# INLINE hashKey #-}
hashKey :: Hashable k => k -> Int
hashKey key = hashWithSalt 0x12345678 key

-- | Round up to next power of 2.
{-# INLINE nextPow2 #-}
nextPow2 :: Int -> Int
nextPow2 n
  | n <= 1    = 1
  | otherwise = go 1
  where
    go !x | x >= n    = x
          | otherwise = go (x * 2)

-- | Mutable state counter (unboxed).
data IntVar s = IntVar !(MutablePrimArray s Int)

{-# INLINE newIntVar #-}
newIntVar :: Int -> ST s (IntVar s)
newIntVar n = do
  arr <- newPrimArray 1
  writePrimArray arr 0 n
  return (IntVar arr)

{-# INLINE readIntVar #-}
readIntVar :: IntVar s -> ST s Int
readIntVar (IntVar arr) = readPrimArray arr 0

{-# INLINE writeIntVar #-}
writeIntVar :: IntVar s -> Int -> ST s ()
writeIntVar (IntVar arr) n = writePrimArray arr 0 n

{-# INLINE modifyIntVar #-}
modifyIntVar :: IntVar s -> (Int -> Int) -> ST s ()
modifyIntVar var f = do
  n <- readIntVar var
  writeIntVar var (f n)

-- | ElasticHashTable internal representation.
--
-- Single flat array with fingerprint metadata for cache-friendly probing.
-- Keys are routed to exactly 2 candidate virtual subarrays via power-of-two-choices.
-- All sizes are powers of 2 for branchless masking.
data HashTable_ s k v = HashTable_
  { _meta         :: !(MutableByteArray s)
    -- ^ 1 byte per slot: 0x00=empty, 0x01=tombstone, 0x02..0xFF=fingerprint
  , _table        :: !(MutableArray s (Entry k v))
    -- ^ Flat array of entries, all virtual subs contiguous
  , _numSubarrays :: !Int
  , _numSubMask   :: !Int
    -- ^ numSubarrays - 1, for .&. masking
  , _subSize      :: !Int
    -- ^ Each virtual sub = _subSize slots (power of 2)
  , _subSizeMask  :: !Int
    -- ^ subSize - 1, for .&. masking
  , _size         :: !(IntVar s)
  , _capacity     :: !Int
  }

-- | Create a new ElasticHashTable.
new_ :: Double -> Int -> ST s (HashTable_ s k v)
new_ _delta capacity = do
  let !numSub0 = max 4 (min 64 (ceilLog2' capacity + 2))
      !numSub = nextPow2 numSub0
      !numSubMask = numSub - 1
      !subSize0 = max 4 (capacity `div` numSub)
      !subSize = nextPow2 subSize0
      !subSizeMask = subSize - 1
      !totalSlots = numSub * subSize

  meta <- newByteArray totalSlots
  setByteArray meta 0 totalSlots metaEmpty

  table <- newArray totalSlots Empty

  sizeVar <- newIntVar 0

  return HashTable_
    { _meta         = meta
    , _table        = table
    , _numSubarrays = numSub
    , _numSubMask   = numSubMask
    , _subSize      = subSize
    , _subSizeMask  = subSizeMask
    , _size         = sizeVar
    , _capacity     = capacity
    }

ceilLog2' :: Int -> Int
ceilLog2' n
  | n <= 1    = 1
  | otherwise = go 0 1
  where
    go !acc !x
      | x >= n    = acc
      | otherwise = go (acc + 1) (x * 2)

-- | Insert a key-value pair.
{-# INLINEABLE insert_ #-}
insert_ :: Hashable k => HashTable_ s k v -> k -> v -> ST s ()
insert_ HashTable_{..} key val = do
  let !h = hashKey key
      !fp = fingerprint h
      !primary = (h `shiftR` 32) .&. _numSubMask
      !h2 = h * 0x517cc1b727220a95
      !secondary' = (h2 `shiftR` 32) .&. _numSubMask
      !secondary = if secondary' == primary
                   then (secondary' + 1) .&. _numSubMask
                   else secondary'
      !basePri = primary * _subSize
      !baseSec = secondary * _subSize
      !homePri = h .&. _subSizeMask
      !homeSec = h2 .&. _subSizeMask

  result <- probeInsertSub _meta _table basePri _subSize _subSizeMask homePri fp key val
  case result of
    2 -> return ()
    1 -> modifyIntVar _size (+ 1)
    _ -> do
      result2 <- probeInsertSub _meta _table baseSec _subSize _subSizeMask homeSec fp key val
      case result2 of
        2 -> return ()
        1 -> modifyIntVar _size (+ 1)
        _ -> return ()

-- | Merged find+insert probe for a virtual subarray.
-- Returns: 0 = failed (no space), 1 = new insert, 2 = updated existing
{-# INLINE probeInsertSub #-}
probeInsertSub :: Hashable k
               => MutableByteArray s -> MutableArray s (Entry k v)
               -> Int -> Int -> Int -> Int -> Word8 -> k -> v -> ST s Int
probeInsertSub meta table base subSize subSizeMask home fp key val =
  go 0 home (-1)
  where
    nextLocal !idx = (idx + 1) .&. subSizeMask
    {-# INLINE nextLocal #-}

    go !probe !localIdx !firstEmpty
      | probe >= subSize = case firstEmpty of
          -1 -> return 0
          _  -> do
            let !slot = base + firstEmpty
            writeByteArray meta slot fp
            writeArray table slot (Entry key val)
            return 1
      | otherwise = do
          let !slot = base + localIdx
          m <- readByteArray meta slot
          if (m :: Word8) == metaEmpty
            then do
              let !insertLocal = if firstEmpty == -1 then localIdx else firstEmpty
                  !absSlot = base + insertLocal
              writeByteArray meta absSlot fp
              writeArray table absSlot (Entry key val)
              return 1
            else if m == metaTombstone
              then do
                let !fe = if firstEmpty == -1 then localIdx else firstEmpty
                go (probe + 1) (nextLocal localIdx) fe
              else if m == fp
                then do
                  e <- readArray table slot
                  case e of
                    Entry k _ | k == key -> do
                      writeArray table slot (Entry key val)
                      return 2
                    _ -> go (probe + 1) (nextLocal localIdx) firstEmpty
                else
                  go (probe + 1) (nextLocal localIdx) firstEmpty

-- | Look up a key.
{-# INLINEABLE lookup_ #-}
lookup_ :: Hashable k => HashTable_ s k v -> k -> ST s (Maybe v)
lookup_ HashTable_{..} key = do
  let !h = hashKey key
      !fp = fingerprint h
      !primary = (h `shiftR` 32) .&. _numSubMask
      !h2 = h * 0x517cc1b727220a95
      !secondary' = (h2 `shiftR` 32) .&. _numSubMask
      !secondary = if secondary' == primary
                   then (secondary' + 1) .&. _numSubMask
                   else secondary'
      !basePri = primary * _subSize
      !baseSec = secondary * _subSize
      !homePri = h .&. _subSizeMask
      !homeSec = h2 .&. _subSizeMask

  result <- probeLookupSub _meta _table basePri _subSize _subSizeMask homePri fp key
  case result of
    Just v  -> return (Just v)
    Nothing -> probeLookupSub _meta _table baseSec _subSize _subSizeMask homeSec fp key

-- | Fingerprint-filtered lookup probe for a virtual subarray.
{-# INLINE probeLookupSub #-}
probeLookupSub :: Hashable k
               => MutableByteArray s -> MutableArray s (Entry k v)
               -> Int -> Int -> Int -> Int -> Word8 -> k -> ST s (Maybe v)
probeLookupSub meta table base subSize subSizeMask home fp key =
  go 0 home
  where
    nextLocal !idx = (idx + 1) .&. subSizeMask
    {-# INLINE nextLocal #-}

    go !probe !localIdx
      | probe >= subSize = return Nothing
      | otherwise = do
          let !slot = base + localIdx
          m <- readByteArray meta slot
          if (m :: Word8) == metaEmpty
            then return Nothing
            else if m == fp
              then do
                e <- readArray table slot
                case e of
                  Entry k v | k == key -> return (Just v)
                  _ -> go (probe + 1) (nextLocal localIdx)
              else
                go (probe + 1) (nextLocal localIdx)

-- | Delete a key.
{-# INLINEABLE delete_ #-}
delete_ :: Hashable k => HashTable_ s k v -> k -> ST s ()
delete_ HashTable_{..} key = do
  let !h = hashKey key
      !fp = fingerprint h
      !primary = (h `shiftR` 32) .&. _numSubMask
      !h2 = h * 0x517cc1b727220a95
      !secondary' = (h2 `shiftR` 32) .&. _numSubMask
      !secondary = if secondary' == primary
                   then (secondary' + 1) .&. _numSubMask
                   else secondary'
      !basePri = primary * _subSize
      !baseSec = secondary * _subSize
      !homePri = h .&. _subSizeMask
      !homeSec = h2 .&. _subSizeMask

  deleted <- probeDeleteSub _meta _table basePri _subSize _subSizeMask homePri fp key
  if deleted
    then modifyIntVar _size (\x -> x - 1)
    else do
      deleted2 <- probeDeleteSub _meta _table baseSec _subSize _subSizeMask homeSec fp key
      when deleted2 $ modifyIntVar _size (\x -> x - 1)

-- | Fingerprint-filtered delete probe for a virtual subarray.
{-# INLINE probeDeleteSub #-}
probeDeleteSub :: Hashable k
               => MutableByteArray s -> MutableArray s (Entry k v)
               -> Int -> Int -> Int -> Int -> Word8 -> k -> ST s Bool
probeDeleteSub meta table base subSize subSizeMask home fp key =
  go 0 home
  where
    nextLocal !idx = (idx + 1) .&. subSizeMask
    {-# INLINE nextLocal #-}

    go !probe !localIdx
      | probe >= subSize = return False
      | otherwise = do
          let !slot = base + localIdx
          m <- readByteArray meta slot
          if (m :: Word8) == metaEmpty
            then return False
            else if m == fp
              then do
                e <- readArray table slot
                case e of
                  Entry k _ | k == key -> do
                    writeByteArray meta slot metaTombstone
                    writeArray table slot Tombstone
                    return True
                  _ -> go (probe + 1) (nextLocal localIdx)
              else
                go (probe + 1) (nextLocal localIdx)

-- | Get current size.
size_ :: HashTable_ s k v -> ST s Int
size_ HashTable_{..} = readIntVar _size

-- | Fold over all entries.
foldM_ :: (a -> (k, v) -> ST s a) -> a -> HashTable_ s k v -> ST s a
foldM_ f z0 HashTable_{..} =
  go z0 0
  where
    !totalSlots = _numSubarrays * _subSize
    go !z !i
      | i >= totalSlots = return z
      | otherwise = do
          m <- readByteArray _meta i
          if (m :: Word8) >= 0x02
            then do
              e <- readArray _table i
              case e of
                Entry k v -> do z' <- f z (k, v); go z' (i + 1)
                _         -> go z (i + 1)
            else go z (i + 1)

-- | Convert to list.
toList_ :: HashTable_ s k v -> ST s [(k, v)]
toList_ ht = foldM_ (\acc kv -> return (kv : acc)) [] ht
