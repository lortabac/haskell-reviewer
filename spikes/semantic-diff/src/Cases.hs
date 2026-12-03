-- | Hand-made cases. A case file has sections "== base A.hs" and
-- "== head A.hs"; each is a loose module. Throwaway spike code.
module Cases
  ( loadCase,
  )
where

import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import HaskellReviewer.Core.ModuleModel (ModuleParse (..))
import HaskellReviewer.Core.Modules (ModuleId (..))
import HaskellReviewer.Core.Parser (defaultParseSettings)
import HaskellReviewer.Core.RelPath (relPathFromSegments)
import HaskellReviewer.Effects.Parser (parseGuarded)
import Match (ModPair (..), SideMod (..))
import Units (moduleUnits)

-- | The module pairs of a case file's text. Equal texts are dropped,
-- like unchanged modules.
loadCase :: Text -> IO [ModPair]
loadCase t = do
  let secs = sections (Text.lines t)
      bySide s = Map.fromList [(n, body) | (s', n, body) <- secs, s' == s]
      bs = bySide "base"
      hs = bySide "head"
      names = Map.keys (Map.union bs hs)
  ps <- mapM (pairOf bs hs) names
  pure [p | Just p <- ps]
  where
    pairOf bs hs n = do
      b <- traverse (side n) (Map.lookup n bs)
      h <- traverse (side n) (Map.lookup n hs)
      let same = case (b, h) of
            (Just x, Just y) -> x.text == y.text
            _ -> False
          mid = LooseModule (fromMaybe (error "bad path") (relPathFromSegments [n]))
      pure (if same then Nothing else Just ModPair {mid = mid, base = b, head = h, settingsDiffer = False})
    side n body = do
      r <- parseGuarded defaultParseSettings body
      pure
        SideMod
          { path = n,
            text = body,
            parsed = case r of
              Parsed pm -> Just (pm, moduleUnits body pm)
              TextOnly _ -> Nothing
          }

sections :: [Text] -> [(Text, Text, Text)]
sections = go
  where
    go = \case
      [] -> []
      l : ls
        | Just rest <- Text.stripPrefix "== " l,
          [s, n] <- Text.words rest ->
            let (body, more) = break (Text.isPrefixOf "== ") ls
             in (s, n, Text.unlines body) : go more
        | otherwise -> go ls
