{-# LANGUAGE CPP #-}
{-# LANGUAGE MagicHash #-}

module Mask (lowMask) where

import GHC.Exts
  (Word (W#), isTrue#, leWord#, minusWord#, uncheckedShiftL#, word2Int#)

#include "MachDeps.h"

-- | A word with the lowest @n@ bits set.
lowMask :: Word -> Word
lowMask (W# n) =
  if isTrue# (leWord# WORD_SIZE_IN_BITS## n)
    then
#if WORD_SIZE_IN_BITS == 64
      0xFFFFFFFFFFFFFFFF
#elif WORD_SIZE_IN_BITS == 32
      0xFFFFFFFF
#else
#error "unknown word size"
#endif
    else W# (minusWord# (uncheckedShiftL# 1## (word2Int# n)) 1##)
