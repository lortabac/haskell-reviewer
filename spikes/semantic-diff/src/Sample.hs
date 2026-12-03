-- | The sample key: an FNV-1a hash of (project, module, decl, "t01").
-- Main takes the 20 lowest per class. Throwaway spike code.
module Sample
  ( fnv,
    sampleKey,
  )
where

import Data.Bits (xor)
import Data.Char (ord)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word64)

fnv :: Text -> Word64
fnv = Text.foldl' (\h c -> (h `xor` fromIntegral (ord c)) * 1099511628211) 14695981039346656037

sampleKey :: Text -> Text -> Text -> Word64
sampleKey proj m d = fnv (Text.intercalate "\0" [proj, m, d, "t01"])
