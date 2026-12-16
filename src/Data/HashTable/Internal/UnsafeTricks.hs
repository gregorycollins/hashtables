{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP          #-}
#ifdef UNSAFETRICKS
{-# LANGUAGE MagicHash    #-}
#endif

module Data.HashTable.Internal.UnsafeTricks
  ( Key
  , toKey
  , fromKey
  , emptyRecord
  , deletedRecord
  , keyIsEmpty
  , keyIsDeleted
  , writeDeletedElement
  , makeEmptyVector
  ) where

import           Control.Monad.Primitive
import           Data.Vector.Mutable (MVector)
import qualified Data.Vector.Mutable as M
#ifdef UNSAFETRICKS
import           GHC.Exts
import           Unsafe.Coerce
#endif


------------------------------------------------------------------------------
#ifdef UNSAFETRICKS
type Key a = Any

#else
data Key a = Key !a
           | EmptyElement
           | DeletedElement
  deriving (Show)
#endif


------------------------------------------------------------------------------
-- Type signatures
emptyRecord :: Key a
deletedRecord :: Key a
keyIsEmpty :: Key a -> Bool
keyIsDeleted :: Key a -> Bool
makeEmptyVector :: PrimMonad m => Int -> m (MVector (PrimState m) (Key a))
writeDeletedElement :: PrimMonad m =>
                       MVector (PrimState m) (Key a) -> Int -> m ()
toKey :: a -> Key a
fromKey :: Key a -> a


#ifdef UNSAFETRICKS
#if __GLASGOW_HASKELL__ >= 900
#define FORCE_KEY(x) !x
#else
#define FORCE_KEY(x) x
#endif

data TombStone = EmptyElement
               | DeletedElement

{-# NOINLINE emptyRecord #-}
emptyRecord = unsafeCoerce EmptyElement

{-# NOINLINE deletedRecord #-}
deletedRecord = unsafeCoerce DeletedElement

-- Both sides are evaluated before their pointers are compared. Optimised
-- code makes 'emptyRecord' and 'deletedRecord' the static constructor
-- closures, so the comparison works either way. In code run by the GHCi
-- bytecode interpreter they are lazy top-level values, and an evaluated and
-- an unevaluated reference to the same one are different pointers. Without
-- the forcing, 'keyIsEmpty emptyRecord' is False there, and the linear hash
-- table then reads the empty marker as a bucket and crashes.
--
-- The argument is only forced on GHC 9.0 and later. Before 9.0,
-- 'unsafeCoerce' was a plain cast, and once the argument is known to be
-- evaluated GHC 8 moves the 'fromKey' and the field reads that follow
-- @keyIsEmpty x@ ahead of the test (GHC issue #16893). On the empty marker,
-- which has no fields, that reads garbage and the compiled code segfaults.
{-# INLINE keyIsEmpty #-}
keyIsEmpty FORCE_KEY(a) = case emptyRecord of
                  !e -> isTrue# (reallyUnsafePtrEquality# a e ==# 1#)

{-# INLINE keyIsDeleted #-}
keyIsDeleted FORCE_KEY(a) = case deletedRecord of
                    !d -> isTrue# (reallyUnsafePtrEquality# a d ==# 1#)

{-# INLINE toKey #-}
toKey = unsafeCoerce

{-# INLINE fromKey #-}
fromKey = unsafeCoerce

#else

emptyRecord = EmptyElement

deletedRecord = DeletedElement

keyIsEmpty EmptyElement = True
keyIsEmpty _            = False

keyIsDeleted DeletedElement = True
keyIsDeleted _              = False

toKey = Key

fromKey (Key x) = x
fromKey _ = error "impossible"

#endif


------------------------------------------------------------------------------
{-# INLINE makeEmptyVector #-}
makeEmptyVector m = M.replicate m emptyRecord

------------------------------------------------------------------------------
{-# INLINE writeDeletedElement #-}
writeDeletedElement v i = M.unsafeWrite v i deletedRecord
