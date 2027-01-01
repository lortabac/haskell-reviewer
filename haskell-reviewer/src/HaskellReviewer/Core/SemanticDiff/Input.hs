{-# LANGUAGE StrictData #-}

-- | What the semantic diff takes: the changed modules, each on the
-- sides it is on. Re-exported by "HaskellReviewer.Core.SemanticDiff".
module HaskellReviewer.Core.SemanticDiff.Input
  ( ModulePair (..),
    PairSides (..),
    OnBoth (..),
    TextDiff (..),
    ModuleSide (..),
    SideContent (..),
    ParsedSide (..),
  )
where

import Data.Text (Text)
import HaskellReviewer.Core.Cpp.Facts (FactsUsed)
import HaskellReviewer.Core.LineDiff (Run)
import HaskellReviewer.Core.ModuleModel (ParsedModule)
import HaskellReviewer.Core.Modules (ModuleId)
import HaskellReviewer.Core.Parser (ParseSettings)
import HaskellReviewer.Core.RelPath (RelPath)
import HaskellReviewer.Core.Sides (Pair)

-- | One module, on the sides it is on. A 'ModuleId' appears once in the
-- input.
data ModulePair = ModulePair
  { module_ :: ModuleId,
    sides :: PairSides
  }

-- | Which sides have the module.
data PairSides
  = BaseOnly ModuleSide
  | HeadOnly ModuleSide
  | BothSides OnBoth

-- | A module on both sides, and the line diff of its two texts.
data OnBoth = OnBoth
  { sides :: Pair ModuleSide,
    lines :: TextDiff
  }

-- | The caller's line diff of the two texts (exact mode, D-321). The
-- caller runs it, with the time limit (SPEC §11.4.7).
data TextDiff
  = TextDiffed [Run]
  | -- | Over the time limit.
    TextDiffTooSlow
  | -- | Not run: a side is not parsed, and the caller has no text for
    -- it. Read as "the text changed" (Note [Other changes] in
    -- "HaskellReviewer.Core.SemanticDiff.Other").
    TextNotDiffed

-- | A module on one side.
data ModuleSide = ModuleSide
  { path :: RelPath,
    settings :: ParseSettings,
    content :: SideContent
  }

-- | Did it parse?
data SideContent
  = SideParsed ParsedSide
  | -- | Text only (SPEC §3.1).
    SideNotParsed

-- | A parsed module and its text.
data ParsedSide = ParsedSide
  { text :: Text,
    parsed :: ParsedModule,
    -- | The package facts its CPP used ('sameParse').
    used :: FactsUsed
  }
