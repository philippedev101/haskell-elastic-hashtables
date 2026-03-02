{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE RecordWildCards #-}

module Data.HashTable.Internal.Funnel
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
import Data.Bits ((.&.), shiftR, (.|.), xor)
import Data.Word (Word8)
import Data.Primitive.Array
  ( MutableArray, newArray, readArray, writeArray )
import Data.Primitive.ByteArray
  ( MutableByteArray, newByteArray, readByteArray, writeByteArray
  , setByteArray )
import Data.Primitive.PrimArray
  ( PrimArray, indexPrimArray, primArrayFromList
  , MutablePrimArray, newPrimArray, readPrimArray, writePrimArray )

import Data.HashTable.Internal.Common (Entry(..))

-- Metadata byte values
metaEmpty, metaTombstone :: Word8
metaEmpty     = 0x00
metaTombstone = 0x01
{-# INLINE metaEmpty #-}
{-# INLINE metaTombstone #-}

-- | Compute fingerprint from a hash: uses top bits, mapped to 0x02..0xFF range.
{-# INLINE fingerprint #-}
fingerprint :: Int -> Word8
fingerprint h =
  let !top7 = fromIntegral ((h `shiftR` 25) .&. 0x7F) :: Word8
  in top7 .|. 0x02

-- | Compute a single hash for all derivations.
{-# INLINE hashKey #-}
hashKey :: Hashable k => k -> Int
hashKey key = hashWithSalt 0x12345678 key

-- | Mix a base hash with a salt to derive a bucket index cheaply.
-- Replaces per-level hashWithSalt calls with integer arithmetic.
{-# INLINE mixHash #-}
mixHash :: Int -> Int -> Int
mixHash h salt =
  let !mixed = h `xor` (salt * 0x517cc1b727220a95)
  in (mixed `xor` (mixed `shiftR` 16)) .&. maxBound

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

-- | FunnelHashTable internal representation.
--
-- Single flat array with fingerprint metadata. Levels, overflow B, and overflow C
-- are contiguous regions at computed offsets.
data HashTable_ s k v = HashTable_
  { _meta          :: !(MutableByteArray s)
    -- ^ 1 byte per slot: 0x00=empty, 0x01=tombstone, 0x02..0xFF=fingerprint
  , _table         :: !(MutableArray s (Entry k v))
    -- ^ Flat array of entries
  , _levelOffsets  :: !(PrimArray Int)
    -- ^ Start index of each level in the flat array
  , _levelSizes    :: !(PrimArray Int)
    -- ^ Number of buckets per level
  , _alpha         :: !Int
  , _beta          :: !Int
  , _overflowBOff  :: !Int
  , _overflowBSize :: !Int
  , _overflowCOff  :: !Int
  , _cBuckets      :: !Int
  , _cBucketSize   :: !Int
  , _maxProbesB    :: !Int
  , _size          :: !(IntVar s)
  , _capacity      :: !Int
  , _totalSlots    :: !Int
  }

-- | Compute ceiling of log base 2 of (1/δ).
logInvDelta :: Double -> Int
logInvDelta delta =
  let !v = 1.0 / delta
      !l = logBase 2 v :: Double
  in max 1 (ceiling l)

-- | Compute geometric level sizes: level i gets totalBuckets / 2^(i+1) buckets.
computeGeometricLevels :: Int -> Int -> [Int]
computeGeometricLevels totalBuckets numLevels
  | numLevels <= 0 = []
  | numLevels == 1 = [totalBuckets]
  | otherwise =
      let rawSizes = [max 1 (totalBuckets `div` (2 ^ (i + 1))) | i <- [0..numLevels-1]]
          !used = sum rawSizes
          !leftover = totalBuckets - used
      in case rawSizes of
           (r0:rest) -> (r0 + max 0 leftover) : rest
           []        -> []

ceilLog2' :: Int -> Int
ceilLog2' n
  | n <= 1    = 1
  | otherwise = go 0 1
  where
    go !acc !x
      | x >= n    = acc
      | otherwise = go (acc + 1) (x * 2)

-- | Create a new FunnelHashTable.
new_ :: Double -> Int -> ST s (HashTable_ s k v)
new_ delta capacity = do
  let !lid = logInvDelta delta
      !alpha0 = max 1 (ceiling (4.0 * fromIntegral lid + 10.0 :: Double))
      !beta0 = max 2 (2 * lid)
      !beta  = nextPow2 beta0

      !totalForLevels = (capacity * 3) `div` 4
      !totalForOverflow = capacity - totalForLevels

      !totalBuckets = max alpha0 (totalForLevels `div` beta)
      !effectiveAlpha = min alpha0 (max 1 (ceilLog2' totalBuckets + 1))

      levelSizesList = computeGeometricLevels totalBuckets effectiveAlpha
      !levelSizes = primArrayFromList levelSizesList

      -- Compute level offsets: cumulative sum of level slot counts
      levelSlotCounts = [indexPrimArray levelSizes i * beta | i <- [0..effectiveAlpha-1]]
      levelOffsetsList = scanl (+) 0 levelSlotCounts
      !levelOffsets = primArrayFromList (take effectiveAlpha levelOffsetsList)
      !totalLevelSlots = sum levelSlotCounts

      -- Overflow B
      !logN = max 1 (ceilLog2' capacity)
      !logLogN = max 4 (ceilLog2' logN)
      !ovBSize = max 16 (logLogN * 4)
      !ovBOff = totalLevelSlots

      -- Overflow C
      !overflowCTotal = max 16 (totalForOverflow - ovBSize)
      !cBucketSz = max 2 (2 * lid)
      !cBucks = max 1 (overflowCTotal `div` cBucketSz)
      !ovCOff = ovBOff + ovBSize

      !totalSlots = ovCOff + cBucks * cBucketSz

  -- Allocate flat arrays
  meta <- newByteArray totalSlots
  setByteArray meta 0 totalSlots metaEmpty

  table <- newArray totalSlots Empty

  sizeVar <- newIntVar 0

  return HashTable_
    { _meta          = meta
    , _table         = table
    , _levelOffsets  = levelOffsets
    , _levelSizes    = levelSizes
    , _alpha         = effectiveAlpha
    , _beta          = beta
    , _overflowBOff  = ovBOff
    , _overflowBSize = ovBSize
    , _overflowCOff  = ovCOff
    , _cBuckets      = cBucks
    , _cBucketSize   = cBucketSz
    , _maxProbesB    = max 4 logLogN
    , _size          = sizeVar
    , _capacity      = capacity
    , _totalSlots    = totalSlots
    }

-- | Insert a key-value pair.
{-# INLINEABLE insert_ #-}
insert_ :: Hashable k => HashTable_ s k v -> k -> v -> ST s ()
insert_ ht@HashTable_{..} key val = do
  let !h = hashKey key
      !fp = fingerprint h

  -- First check if key already exists (update in place)
  existing <- findSlotIdx ht h fp key
  case existing of
    -1 -> do
      inserted <- insertLevels ht h fp key val
      when (not inserted) $ do
        inserted2 <- insertOverflowB ht h fp key val
        when (not inserted2) $
          insertOverflowC ht h fp key val
      modifyIntVar _size (+ 1)
    idx -> do
      writeByteArray _meta idx fp
      writeArray _table idx (Entry key val)

-- | Try to insert into the leveled structure.
{-# INLINE insertLevels #-}
insertLevels :: Hashable k
             => HashTable_ s k v -> Int -> Word8 -> k -> v -> ST s Bool
insertLevels HashTable_{..} h fp key val = go 0
  where
    go !lvl
      | lvl >= _alpha = return False
      | otherwise = do
          let !numBuckets = indexPrimArray _levelSizes lvl
              !levelOff = indexPrimArray _levelOffsets lvl
              !bucketIdx = mixHash h lvl `rem` numBuckets
              !start = levelOff + bucketIdx * _beta
          inserted <- scanAndInsertFP _meta _table start _beta fp key val
          if inserted
            then return True
            else go (lvl + 1)

-- | Scan a bucket with fingerprint filtering: merged find+insert.
-- Returns True if inserted or updated.
{-# INLINE scanAndInsertFP #-}
scanAndInsertFP :: Hashable k
                => MutableByteArray s -> MutableArray s (Entry k v)
                -> Int -> Int -> Word8 -> k -> v -> ST s Bool
scanAndInsertFP meta table start len fp key val = go 0 (-1)
  where
    go !i !firstEmpty
      | i >= len = case firstEmpty of
          -1 -> return False
          _  -> do
            writeByteArray meta firstEmpty fp
            writeArray table firstEmpty (Entry key val)
            return True
      | otherwise = do
          let !idx = start + i
          m <- readByteArray meta idx
          if (m :: Word8) == metaEmpty
            then do
              let !insertIdx = if firstEmpty == -1 then idx else firstEmpty
              writeByteArray meta insertIdx fp
              writeArray table insertIdx (Entry key val)
              return True
            else if m == metaTombstone
              then go (i + 1) (if firstEmpty == -1 then idx else firstEmpty)
              else if m == fp
                then do
                  e <- readArray table idx
                  case e of
                    Entry k _ | k == key -> do
                      writeArray table idx (Entry key val)
                      return True
                    _ -> go (i + 1) firstEmpty
                else
                  go (i + 1) firstEmpty

-- | Try to insert into overflow B (hash-based probing).
{-# INLINE insertOverflowB #-}
insertOverflowB :: HashTable_ s k v -> Int -> Word8 -> k -> v -> ST s Bool
insertOverflowB HashTable_{..} h fp key val = go 0
  where
    go !probe
      | probe >= _maxProbesB = return False
      | otherwise = do
          let !idx = _overflowBOff + mixHash h (0x7F + probe) `rem` _overflowBSize
          m <- readByteArray _meta idx
          if (m :: Word8) == metaEmpty || m == metaTombstone
            then do
              writeByteArray _meta idx fp
              writeArray _table idx (Entry key val)
              return True
            else go (probe + 1)

-- | Insert into overflow C (power-of-two-choices).
{-# INLINE insertOverflowC #-}
insertOverflowC :: HashTable_ s k v -> Int -> Word8 -> k -> v -> ST s ()
insertOverflowC HashTable_{..} h fp key val = do
  let !bucket1 = mixHash h 0xC1 `rem` _cBuckets
      !bucket2 = mixHash h 0xC2 `rem` _cBuckets
  -- Count occupancy using metadata (no boxed reads)
  occ1 <- countOccupancyMeta _meta (_overflowCOff + bucket1 * _cBucketSize) _cBucketSize
  occ2 <- countOccupancyMeta _meta (_overflowCOff + bucket2 * _cBucketSize) _cBucketSize
  let !chosenBucket = if occ1 <= occ2 then bucket1 else bucket2
      !start = _overflowCOff + chosenBucket * _cBucketSize
  inserted <- scanAndInsertSimpleFP _meta _table start _cBucketSize fp key val
  when (not inserted) $ do
    let !otherBucket = if chosenBucket == bucket1 then bucket2 else bucket1
        !otherStart = _overflowCOff + otherBucket * _cBucketSize
    _ <- scanAndInsertSimpleFP _meta _table otherStart _cBucketSize fp key val
    return ()

-- | Count occupied slots using metadata (avoids reading boxed entries).
{-# INLINE countOccupancyMeta #-}
countOccupancyMeta :: MutableByteArray s -> Int -> Int -> ST s Int
countOccupancyMeta meta start len = go 0 0
  where
    go !count !i
      | i >= len  = return count
      | otherwise = do
          m <- readByteArray meta (start + i)
          if (m :: Word8) >= 0x02
            then go (count + 1) (i + 1)
            else go count (i + 1)

-- | Simple insert (for overflow C) with fingerprint.
{-# INLINE scanAndInsertSimpleFP #-}
scanAndInsertSimpleFP :: MutableByteArray s -> MutableArray s (Entry k v)
                      -> Int -> Int -> Word8 -> k -> v -> ST s Bool
scanAndInsertSimpleFP meta table start len fp key val = go 0
  where
    go !i
      | i >= len = return False
      | otherwise = do
          let !idx = start + i
          m <- readByteArray meta idx
          if (m :: Word8) == metaEmpty || m == metaTombstone
            then do
              writeByteArray meta idx fp
              writeArray table idx (Entry key val)
              return True
            else go (i + 1)

-- | Find the flat index where a key is stored, or -1 if not found.
-- Takes a precomputed base hash to avoid recomputing.
{-# INLINEABLE findSlotIdx #-}
findSlotIdx :: Hashable k => HashTable_ s k v -> Int -> Word8 -> k -> ST s Int
findSlotIdx HashTable_{..} h fp key = do
  result <- searchLevels 0
  case result of
    -1 -> do
      resultB <- searchOverflowB 0
      case resultB of
        -1 -> searchOverflowC
        idx -> return idx
    idx -> return idx
  where
    searchLevels !lvl
      | lvl >= _alpha = return (-1)
      | otherwise = do
          let !numBuckets = indexPrimArray _levelSizes lvl
              !levelOff = indexPrimArray _levelOffsets lvl
              !bucketIdx = mixHash h lvl `rem` numBuckets
              !start = levelOff + bucketIdx * _beta
          result <- scanForKeyFP _meta _table start _beta fp key
          case result of
            -1 -> searchLevels (lvl + 1)
            idx -> return idx

    searchOverflowB !probe
      | probe >= _maxProbesB = return (-1)
      | otherwise = do
          let !idx = _overflowBOff + mixHash h (0x7F + probe) `rem` _overflowBSize
          m <- readByteArray _meta idx
          if (m :: Word8) == metaEmpty
            then return (-1)
            else if m == fp
              then do
                e <- readArray _table idx
                case e of
                  Entry k _ | k == key -> return idx
                  _ -> searchOverflowB (probe + 1)
              else searchOverflowB (probe + 1)

    searchOverflowC = do
      let !bucket1 = mixHash h 0xC1 `rem` _cBuckets
          !bucket2 = mixHash h 0xC2 `rem` _cBuckets
      result1 <- scanForKeyFP _meta _table (_overflowCOff + bucket1 * _cBucketSize) _cBucketSize fp key
      case result1 of
        -1 -> scanForKeyFP _meta _table (_overflowCOff + bucket2 * _cBucketSize) _cBucketSize fp key
        idx -> return idx

-- | Scan a range of slots for a matching key using fingerprint filtering.
-- Returns the flat index, or -1 if not found.
-- Stops early on Empty.
{-# INLINE scanForKeyFP #-}
scanForKeyFP :: Hashable k
             => MutableByteArray s -> MutableArray s (Entry k v)
             -> Int -> Int -> Word8 -> k -> ST s Int
scanForKeyFP meta table start len fp key = go 0
  where
    go !i
      | i >= len = return (-1)
      | otherwise = do
          let !idx = start + i
          m <- readByteArray meta idx
          if (m :: Word8) == metaEmpty
            then return (-1)
            else if m == fp
              then do
                e <- readArray table idx
                case e of
                  Entry k _ | k == key -> return idx
                  _ -> go (i + 1)
              else
                go (i + 1)

-- | Look up a key.
{-# INLINEABLE lookup_ #-}
lookup_ :: Hashable k => HashTable_ s k v -> k -> ST s (Maybe v)
lookup_ ht@HashTable_{..} key = do
  let !h = hashKey key
      !fp = fingerprint h
  idx <- findSlotIdx ht h fp key
  if idx == -1
    then return Nothing
    else do
      e <- readArray _table idx
      case e of
        Entry _ v -> return (Just v)
        _         -> return Nothing

-- | Delete a key.
{-# INLINEABLE delete_ #-}
delete_ :: Hashable k => HashTable_ s k v -> k -> ST s ()
delete_ ht@HashTable_{..} key = do
  let !h = hashKey key
      !fp = fingerprint h
  idx <- findSlotIdx ht h fp key
  when (idx /= -1) $ do
    writeByteArray _meta idx metaTombstone
    writeArray _table idx Tombstone
    modifyIntVar _size (\x -> x - 1)

-- | Get current size.
size_ :: HashTable_ s k v -> ST s Int
size_ HashTable_{..} = readIntVar _size

-- | Fold over all entries.
foldM_ :: (a -> (k, v) -> ST s a) -> a -> HashTable_ s k v -> ST s a
foldM_ f z0 HashTable_{..} =
  go z0 0
  where
    go !z !i
      | i >= _totalSlots = return z
      | otherwise = do
          m <- readByteArray _meta i
          if (m :: Word8) >= 0x02
            then do
              e <- readArray _table i
              case e of
                Entry k v -> do z' <- f z (k, v); go z' (i + 1)
                _         -> go z (i + 1)
            else go z (i + 1)

-- | Convert to list of key-value pairs.
toList_ :: HashTable_ s k v -> ST s [(k, v)]
toList_ ht = foldM_ (\acc kv -> return (kv : acc)) [] ht
