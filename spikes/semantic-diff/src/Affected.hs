-- | Affected (G15): one batched scan for many targets. Copies the
-- matching of 'moduleMatches' in "HaskellReviewer.Core.References".
-- Throwaway spike code.
module Affected
  ( Hit (..),
    Scan (..),
    batchScan,
    Users (..),
    usersOf,
  )
where

import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import HaskellReviewer.Core.Entities (ExportSet)
import HaskellReviewer.Core.ModuleModel (ParsedModule (..))
import HaskellReviewer.Core.Modules (ModuleId)
import HaskellReviewer.Core.Names (DeclId, declName)
import HaskellReviewer.Core.Occurrences
  ( Occurrence (..),
    Resolution (..),
    Role (..),
    TokenIx (..),
    occurrenceAt,
    occurrenceList,
  )
import HaskellReviewer.Core.References (hasKey, keyHash)
import HaskellReviewer.Core.Resolve
  ( ModuleResolution (..),
    ModuleState (..),
    ParsedInput (..),
    ResolveInput (..),
    Resolved (..),
    Target (..),
    resolveModuleOnly,
  )
import HaskellReviewer.Core.Span (Span (..))
import HaskellReviewer.Core.Tokens (tokenSpanAt)
import HaskellReviewer.Session.Index (Indexed (..), ParsedSource (..), SlotState (..))
import Units

data Hit = Hit
  { user :: ModuleId,
    span :: Span,
    role :: Role,
    target :: (ModuleId, DeclId),
    heuristic :: Bool
  }

data Scan = Scan
  { candidates :: Int,
    resolvedCount :: Int,
    hits :: [Hit],
    memo :: Map ModuleId ExportSet
  }

-- | One pass over the side for all targets.
batchScan :: ResolveInput -> Map ModuleId SlotState -> Set (ModuleId, DeclId) -> Scan
batchScan input states targets =
  Scan
    { candidates = length cands,
      resolvedCount = length done,
      hits = concat [moduleHits i p r | (i, p, r) <- done],
      memo = memo'
    }
  where
    names = Set.fromList [n | (_, d) <- Set.toList targets, Just n <- [declName d]]
    keys = map keyHash (Set.toList names)
    homes = Set.fromList (map fst (Set.toList targets))
    cands =
      [ i
      | (i, Ready (IndexedParsed s)) <- Map.toList states,
        i `Set.member` homes || any (hasKey s.occKeys) keys
      ]
    keep n = n `Set.member` names
    withMemo m = ResolveInput {graph = input.graph, state = input.state, memo = m}
    (memo', doneRev) = foldl' step (input.memo, []) cands
    done = reverse doneRev
    step (m, acc) i = case input.state i of
      ModuleParsed p
        | Just r <- resolveModuleOnly (withMemo m) i keep ->
            (m `Map.union` r.newFinal, (i, p, r) : acc)
      _ -> (m, acc)
    moduleHits self p res =
      [x | (TokenIx i, o) <- toks, x <- hitAt i o]
      where
        isHome = self `Set.member` homes
        occs = p.parsed.occurrences
        toks
          | isHome = occurrenceList occs
          | otherwise =
              [ (TokenIx i, o)
              | let rs = IntMap.keysSet res.names <> IntMap.keysSet res.punFields,
                i <- IntSet.toAscList rs,
                Just o <- [occurrenceAt occs (TokenIx i)]
              ]
        hitAt i o = mainHit <> punHit
          where
            mainHit = case o.resolution of
              TopLevelRef d _ | isHome, (self, d) `Set.member` targets -> [mk o.role (self, d) False]
              FreeRef _ -> resolvedHit o.role (IntMap.lookup i res.names)
              _ -> []
            punHit = case o.punField of
              Just (TopLevelRef d _) | isHome, (self, d) `Set.member` targets -> [mk Use (self, d) False]
              Just (FreeRef _) -> resolvedHit Use (IntMap.lookup i res.punFields)
              _ -> []
            resolvedHit r = \case
              Just (Exact (DeclTarget m d)) | (m, d) `Set.member` targets -> [mk r (m, d) False]
              Just (Heuristic _ (DeclTarget m d)) | (m, d) `Set.member` targets -> [mk r (m, d) True]
              _ -> []
            mk r t h = Hit self (tokenSpanAt p.parsed.tokens i) r t h

-- | Users: enclosing top-level unit of each hit, minus imports and
-- exports, the target itself and touched units.
data Users = Users
  { -- | (user module, user id) to the targets it uses.
    users :: Map (ModuleId, DeclId) (Set (ModuleId, DeclId)),
    dropImportExport :: Int,
    dropSelf :: Int,
    dropTouched :: Int,
    dropNoUnit :: Int,
    heuristicHits :: Int
  }

usersOf ::
  Map ModuleId SlotState ->
  -- | Is this user touched (or gone on head)?
  ((ModuleId, DeclId) -> Bool) ->
  [Hit] ->
  Users
usersOf states touched hits =
  Users
    { users = Map.fromListWith (<>) [(u, Set.singleton h.target) | (h, Just u) <- kept, not (touched u), not (isSelf h u)],
      dropImportExport = length [() | h <- hits, h.role `elem` [Import, Export]],
      dropSelf = length [() | (h, Just u) <- kept, isSelf h u],
      dropTouched = length [() | (h, Just u) <- kept, not (isSelf h u), touched u],
      dropNoUnit = length [() | (_, Nothing) <- kept],
      heuristicHits = length [() | h <- hits, h.heuristic]
    }
  where
    kept = [(h, enclosing h) | h <- hits, h.role `notElem` [Import, Export]]
    isSelf h u = u == h.target || selfNested h u
    -- A stub: uses inside the target's own class or type (a method of a
    -- changed class, say) are not dropped. Self drops are exact
    -- matches only: the user unit is the target.
    selfNested _ _ = False
    unitsByModule =
      Map.fromList
        [ (i, [(u.declId, sp) | u <- mu.units, (sp, _) <- u.spans])
        | i <- Set.toList (Set.fromList [h.user | h <- hits]),
          Just (Ready (IndexedParsed s)) <- [Map.lookup i states],
          let mu = moduleUnits s.text s.parsed
        ]
    enclosing h = case Map.lookup h.user unitsByModule of
      Nothing -> Nothing
      Just us ->
        case sortOn (\(_, sp) -> Down (sp.startLine, sp.startCol)) [(d, sp) | (d, sp) <- us, inside h.span sp] of
          (d, _) : _ -> Just (h.user, d)
          [] -> Nothing
    inside a sp =
      (a.startLine, a.startCol) >= (sp.startLine, sp.startCol)
        && (a.startLine, a.startCol) < (sp.endLine, sp.endCol)
