-- | M4/T01 spike: semantic diff rules and costs. Throwaway.
--
-- > semdiff cases EXPECTED.tsv CASE.txt...
-- > semdiff repo NAME ROOT RANGE OUT RENDER [--affected] [--reverse]
module Main (main) where

import Affected
import Cases
import Classify
import Control.Concurrent.STM (atomically)
import Control.Exception (evaluate)
import Control.Monad (forM, forM_, when)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (sort, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text.IO
import GHC.Clock (getMonotonicTime)
import GHC.Stats (RTSStats (..), getRTSStats, getRTSStatsEnabled)
import HaskellReviewer.Core.LineDiff (LineDiff (..), Op (..), Run (..), Whitespace (..), lineDiff)
import HaskellReviewer.Core.ModuleGraph (buildModuleGraph)
import HaskellReviewer.Core.Modules (ModuleIndex (..), renderModuleId)
import HaskellReviewer.Core.References (RefMatch (..), Reference (..), RefsAnswer (..))
import HaskellReviewer.Core.RelPath (relPathText)
import HaskellReviewer.Core.Resolve (ResolveInput (..))
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Session.Index (Indexed (..), SlotState (..), readStates)
import HaskellReviewer.Session.Resolve (findReferences, moduleState, newResolver)
import LineRule
import Load
import Match
import Numeric (showFFloat, showHex)
import Rename
import Render
import Sample
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (getArgs)
import System.FilePath (takeBaseName, (</>))
import Units

main :: IO ()
main =
  getArgs >>= \case
    "cases" : expected : files -> runCases expected files
    "repo" : name : root : range : out : render : flags ->
      runRepo (Text.pack name) root (Text.pack range) out render flags
    _ -> error "usage: see the README"

nowMs :: IO Double
nowMs = (* 1000) <$> getMonotonicTime

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

ms :: Double -> Text
ms x = Text.pack (showFFloat (Just 1) x "")

-- | Hide the list from the optimiser, so each run computes again.
pick :: Int -> [a] -> [a]
pick i xs = if i < 0 then [] else xs
{-# NOINLINE pick #-}

-- | Run 3 times; min and median ms, and the last result.
time3 :: (Int -> IO a) -> IO (Double, Double, a)
time3 f = do
  rs <- forM [1, 2, 3] $ \i -> do
    t0 <- nowMs
    x <- f i
    t1 <- nowMs
    pure (t1 - t0, x)
  case (sort (map fst rs), reverse rs) of
    (t0 : t1 : _, (_, x) : _) -> pure (t0, t1, x)
    _ -> error "time3: 3 runs"

-- * Output

entryRow :: Text -> Entry -> Text
entryRow proj e =
  Text.intercalate
    "\t"
    [ proj,
      classText e.cls,
      Text.intercalate "," (entryFlags e),
      entryModule e,
      entryId e,
      maybe "-" (kindText . (.unit.kind)) (orElse e.head e.base),
      lines' e.base,
      lines' e.head,
      maybe "" (\s -> Text.pack (showFFloat (Just 3) s "")) e.score,
      if e.short then "short" else "",
      Text.intercalate "," e.bits
    ]
  where
    lines' = maybe "-" (\r -> tshow r.unit.firstLine <> "-" <> tshow r.unit.lastLine)
    orElse a b = maybe b Just a

-- | Force an entry list fully enough to time it.
forceEntries :: [Entry] -> IO Int
forceEntries es = evaluate (sum [Text.length (entryRow "" e) | e <- es])

forceUnits :: [ModPair] -> IO Int
forceUnits ps =
  evaluate $
    sum
      [ length u.spans + sum (map Text.length (concat [st.text, st.head, st.body, st.sigPragma, st.bodyPragma, st.docs, st.comments, st.allTokens, st.renameTokens]))
      | p <- ps,
        Just s <- [p.base, p.head],
        Just (_, mu) <- [s.parsed],
        u <- mu.units,
        let st = u.streams
      ]
      + sum [Map.size mu.areas + length mu.splices | p <- ps, Just s <- [p.base, p.head], Just (_, mu) <- [s.parsed]]

-- * Cases

runCases :: FilePath -> [FilePath] -> IO ()
runCases expectedPath files = do
  expected <- map (Text.splitOn "\t") . filter (not . Text.isPrefixOf "#") . filter (not . Text.null) . Text.lines <$> Text.IO.readFile expectedPath
  got <- forM files $ \f -> do
    let name = Text.pack (takeBaseName f)
    ps <- loadCase =<< Text.IO.readFile f
    let r = diffModules 0.8 ps
        es = [(entryId e, (classText e.cls, Text.intercalate "," (entryFlags e)), e) | e <- r.entries]
        os = [("other:" <> o.area, ("other", ""), Nothing) | o <- r.others]
    pure (name, [(i, c) | (i, c, _) <- es] <> [(i, c) | (i, c, _) <- os], r)
  let table = Map.fromList [(n, xs) | (n, xs, _) <- got]
  forM_ got $ \(n, xs, r) -> do
    Text.IO.putStrLn ("# " <> n)
    forM_ xs $ \(i, (c, f)) -> Text.IO.putStrLn ("#   " <> i <> "\t" <> c <> "\t" <> f)
    forM_ r.entries $ \e -> when (e.cls /= Added && e.cls /= Removed) (Text.IO.putStrLn ("#     bits " <> entryId e <> ": " <> Text.intercalate "," e.bits))
  forM_ expected $ \case
    [c, d, cls, fl] -> do
      let xs = Map.findWithDefault [] c table
          hits = [c' | (d', c') <- xs, d' == d]
          hit = case [h | h <- hits, h == (cls, fl)] <> hits of
            h : _ -> Just h
            [] -> Nothing
          ok = case cls of
            "none" -> null hits
            _ -> (cls, fl) `elem` hits
      Text.IO.putStrLn
        (Text.intercalate "\t" [if ok then "PASS" else "FAIL", c, d, cls, fl, maybe "none" (\(a, b) -> a <> " " <> b) hit])
    row -> Text.IO.putStrLn ("BAD ROW " <> Text.intercalate "|" row)
  -- Every entry and Other line of a case must be expected.
  forM_ got $ \(n, xs, _) ->
    forM_ xs $ \(i, (c, f)) ->
      when ([n, i, c, f] `notElem` expected) $
        Text.IO.putStrLn (Text.intercalate "\t" ["FAIL", n, i, "unexpected", c <> " " <> f])

-- * Repo

runRepo :: Text -> FilePath -> Text -> FilePath -> FilePath -> [String] -> IO ()
runRepo proj root range out renderDir flags = do
  createDirectoryIfMissing True out
  createDirectoryIfMissing True renderDir
  summary <- newIORef ([] :: [Text])
  let say t = Text.IO.putStrLn t >> modifyIORef' summary (<> [t])
      reversed = "--reverse" `elem` flags
      wantAffected = "--affected" `elem` flags
  withRepo nowMs root range $ \l -> do
    say ("project: " <> proj <> "  range: " <> range)
    forM_ l.loadMs $ \(n, t) -> say ("load " <> n <> ": " <> ms t <> " ms")
    let ids =
          (if reversed then reverse else id) $
            Set.toList (Set.fromList (l.changed.head <> l.changed.base))
        pathOf (idx :: ModuleIndex) i = maybe "" relPathText (Map.lookup i idx.paths)
        build i = do
          b <- if i `elem` baseSet then sideMod (pathOf l.indexes.base i) l.readText.base l.states.base i else pure Nothing
          h <- if i `elem` headSet then sideMod (pathOf l.indexes.head i) l.readText.head l.states.head i else pure Nothing
          pure ModPair {mid = i, base = b, head = h, settingsDiffer = i `Set.member` l.settingsChanged}
        baseSet = Set.fromList (Map.keys l.states.base)
        headSet = Set.fromList (Map.keys l.states.head)
    let readyCount st = length [() | Ready (IndexedParsed _) <- Map.elems st]
    say ("indexed: head " <> tshow (Map.size l.states.head) <> " slots, " <> tshow (readyCount l.states.head) <> " parsed; base " <> tshow (Map.size l.states.base) <> " slots, " <> tshow (readyCount l.states.base) <> " parsed")
    say ("changed modules: head " <> tshow (length l.changed.head) <> ", base " <> tshow (length l.changed.base) <> ", union " <> tshow (length ids))
    (smin, smed, pairs) <- time3 $ \i -> do
      ps <- mapM build (pick i ids)
      _ <- forceUnits ps
      pure ps
    say ("slicing (units and streams of changed modules): min " <> ms smin <> " ms, median " <> ms smed <> " ms")
    (cmin, cmed, result) <- time3 $ \i -> do
      let r = diffModules 0.8 (pick i pairs)
      _ <- forceEntries r.entries
      _ <- evaluate (length r.others)
      pure r
    say ("match+classify (t=0.8, renames included): min " <> ms cmin <> " ms, median " <> ms cmed <> " ms")
    -- Entries.
    Text.IO.writeFile (out </> "entries.tsv") (Text.unlines (map (entryRow proj) result.entries))
    Text.IO.writeFile
      (out </> "others.tsv")
      (Text.unlines ([proj <> "\t" <> o.what <> "\t" <> o.area | o <- result.others] <> [proj <> "\t" <> p <> "\tfile-" <> how | (p, how) <- l.otherFiles]))
    when reversed $ say "reversed module order: compare entries.tsv with the forward run"
    -- Counts.
    let es = result.entries
        count f = Map.toList (Map.fromListWith (+) [(f e, 1 :: Int) | e <- es])
    say "== counts per class"
    forM_ (count (classText . (.cls))) $ \(k, n) -> say ("  " <> k <> "\t" <> tshow n)
    say "== counts per class and kind"
    forM_ (count (\e -> classText e.cls <> "/" <> maybe "-" (kindText . (.unit.kind)) (if isJust e.head then e.head else e.base))) $ \(k, n) -> say ("  " <> k <> "\t" <> tshow n)
    say "== flags"
    forM_ ["moved", "renamed", "docs-also"] $ \f ->
      say ("  " <> f <> "\t" <> tshow (length [() | e <- es, f `elem` entryFlags e]))
    say ("  moved+signature\t" <> tshow (length [() | e <- es, e.moved, e.cls == Signature]))
    say ("  renamed short (identical, < 8 tokens)\t" <> tshow (length [() | e <- es, e.short]))
    say ("  renamed cross-module\t" <> tshow (length [() | e <- es, e.renamed, e.moved]))
    say "== reason bits"
    forM_ (Map.toList (Map.fromListWith (+) [(b, 1 :: Int) | e <- es, b <- e.bits])) $ \(k, n) -> say ("  " <> k <> "\t" <> tshow n)
    say ("  formatting with cpp-excluded-only\t" <> tshow (length [() | e <- es, e.cls == Formatting, "cpp-excluded-only" `elem` e.bits]))
    say ("  docs entries that are only a reflow (same words)\t" <> tshow (length [() | e <- es, "docs-reflow" `elem` e.bits]))
    say "== other changes (per module and area)"
    forM_ (Map.toList (Map.fromListWith (+) [(o.area, 1 :: Int) | o <- result.others])) $ \(k, n) -> say ("  " <> k <> "\t" <> tshow n)
    forM_ (Map.toList (Map.fromListWith (+) [("file-" <> how, 1 :: Int) | (_, how) <- l.otherFiles])) $ \(k, n) -> say ("  " <> k <> "\t" <> tshow n)
    say "== data checks"
    say ("  text-only module sides\t" <> tshow result.textOnlyModules)
    forM_ [(sd, p) | p <- pairs, (sd, Just sm) <- [("base" :: Text, p.base), ("head", p.head)], not (isJust sm.parsed)] $ \(sd, p) ->
      say ("    text only: " <> sd <> " " <> renderModuleId p.mid <> " (same text on both sides: " <> tshow (fmap (.text) p.base == fmap (.text) p.head) <> ")")
    say ("  duplicate ids (per module side)\t" <> tshow result.duplicateIds)
    let dups =
          [ (side, renderModuleId p.mid, renderId d)
          | p <- pairs,
            (side, Just sm) <- [("base" :: Text, p.base), ("head", p.head)],
            Just (_, mu) <- [sm.parsed],
            d <- mu.duplicates
          ]
    say ("  duplicate ids by kind: " <> tshow (Map.toList (Map.fromListWith (+) [(Text.takeWhile (/= ':') d, 1 :: Int) | (_, _, d) <- dups])))
    say ("  duplicate ids by class (summed over both sides): " <> tshow (Map.toList (Map.fromListWith (+) [(Text.takeWhile (/= ':') (Text.drop 5 d), 1 :: Int) | (_, _, d) <- dups])))
    say ("  modules with duplicate ids: " <> tshow (Set.size (Set.fromList [m | (_, m, _) <- dups])))
    forM_ (take 12 dups <> take 3 [x | x@(_, _, d) <- dups, "inst:Generic" `Text.isPrefixOf` d]) $ \(sd, m, d) -> say ("    " <> sd <> " " <> m <> " " <> d)
    say ("  module pairs with other parse settings\t" <> tshow result.settingsDifferPairs)
    say ("  settings-only module pairs (same text)\t" <> tshow result.settingsOnly <> " (no entry: " <> tshow result.settingsOnlyQuiet <> "; units compared by tokens: " <> tshow result.settingsOnlyUnits <> ", units with other tokens: " <> tshow result.settingsOnlyEntries <> ")")
    say ("  modules moved unchanged\t" <> tshow (length result.modulesMovedUnchanged) <> " " <> tshow (take 5 result.modulesMovedUnchanged))
    say ("  clause<->standalone misses (same class, add+remove, one module)\t" <> tshow (length result.derivMiss))
    forM_ (take 10 result.derivMiss) $ \(m, a, b) -> say ("    " <> m <> " " <> a <> " | " <> b)
    say ("  signature changes on unexported decls\t" <> tshow result.sigChangedUnexported <> " of " <> tshow (length [() | e <- es, e.cls == Signature]))
    let files = Map.fromListWith (<>) [(p.head >>= Just . (.path), [p.mid]) | p <- pairs]
    say ("  same file in several components (head)\t" <> tshow (length [() | (Just _, ms') <- Map.toList files, length ms' > 1]))
    -- Renames.
    say "== rename pass"
    forM_ [0.7, 0.8, 0.9] $ \t -> do
      let (rs, as) = result.renameInput
      (rmin, rmed, (n, st)) <- time3 $ \i -> do
        let (ps, st) = renamePass t (pick i rs) (pick i as)
        n <- evaluate (length ps)
        _ <- evaluate (st.afterPrefilter + st.scored + st.sharingBigram)
        pure (n, st)
      say
        ( "  t="
            <> tshow t
            <> " R="
            <> tshow st.removed
            <> " A="
            <> tshow st.added
            <> " RxA(same kind)="
            <> tshow st.product
            <> " capHit="
            <> tshow (map kindText st.capHit)
            <> " afterPrefilter="
            <> tshow st.afterPrefilter
            <> " sharing>=1 bigram="
            <> tshow st.sharingBigram
            <> " pairs="
            <> tshow n
            <> " time min "
            <> ms rmin
            <> " ms, median "
            <> ms rmed
            <> " ms"
        )
      let r = diffModules t pairs
          ren = [e | e <- r.entries, e.renamed]
      Text.IO.writeFile (out </> ("renames-" <> show t <> ".tsv")) (Text.unlines (map (entryRow proj) ren))
      say ("    renamed entries " <> tshow (length ren) <> ", cross-module " <> tshow (length [() | e <- ren, e.moved]) <> ", short " <> tshow (length [() | e <- ren, e.short]) <> ", by kind " <> tshow (Map.toList (Map.fromListWith (+) [(maybe "" (kindText . (.unit.kind)) e.head, 1 :: Int) | e <- ren])))
    -- Line rule.
    say "== G2 vs line rule (matched units of module pairs parsed on both sides)"
    (lmin, lmed, rows) <- time3 $ \i -> do
      let rs = concatMap lineRule (pick i pairs)
      _ <- evaluate (length [() | r <- rs, r.line])
      pure rs
    (dmin, dmed, _) <- time3 $ \i -> do
      evaluate
        ( sum
            [ length d.runs
            | p <- pick i pairs,
              Just b <- [p.base],
              Just h <- [p.head],
              let d = lineDiff KeepWhitespace Pair {head = h.text, base = b.text}
            ]
        )
    let cell g ln = length [() | r <- rows, r.g2 == g, r.line == ln]
    say ("  matched units: " <> tshow (length rows))
    say ("  g2 yes, line yes: " <> tshow (cell True True))
    say ("  g2 yes, line no:  " <> tshow (cell True False))
    say ("  g2 no,  line yes: " <> tshow (cell False True))
    say ("  g2 no,  line no:  " <> tshow (cell False False))
    forM_ (Map.toList (Map.fromListWith (+) [(r.cause, 1 :: Int) | r <- rows, r.cause /= ""])) $ \(k, n) -> say ("  cause " <> k <> "\t" <> tshow n)
    say ("  line rule time (lineDiff + mapping): min " <> ms lmin <> " ms, median " <> ms lmed <> " ms")
    say ("  lineDiff alone on the changed module pairs (avoided by G2): min " <> ms dmin <> " ms, median " <> ms dmed <> " ms")
    Text.IO.writeFile
      (out </> "linerule-offdiag.tsv")
      ( Text.unlines
          [ Text.intercalate "\t" [proj, r.moduleText, r.idText, if r.g2 then "g2" else "line", r.cause, tshow r.baseLines, tshow r.headLines]
          | r <- sortOn (\r -> (r.cause, sampleKey proj r.moduleText r.idText)) rows,
            r.cause /= ""
          ]
      )
    -- Samples: 20 per class.
    let byClass = Map.fromListWith (<>) [(e.cls, [e]) | e <- es]
        sampled =
          concat
            [ take 20 (sortOn (\e -> sampleKey proj (entryModule e) (entryId e)) xs)
            | (_, xs) <- Map.toList byClass
            ]
        hashOf e = Text.justifyRight 16 '0' (Text.pack (showHex (sampleKey proj (entryModule e) (entryId e)) ""))
    Text.IO.writeFile (out </> "samples.tsv") (Text.unlines [hashOf e <> "\t" <> entryRow proj e | e <- sampled])
    Text.IO.writeFile (renderDir </> (Text.unpack proj <> "-samples.txt")) (Text.unlines ["@@ " <> hashOf e <> " " <> proj <> "\n" <> renderText e | e <- sampled])
    Text.IO.writeFile (renderDir </> (Text.unpack proj <> "-samples.html")) (page (map renderHtml sampled))
    -- All flagged and moved-or-renamed-only entries, for reading.
    Text.IO.writeFile (renderDir </> (Text.unpack proj <> "-flagged.txt")) (Text.unlines [renderText e | e <- es, e.moved || e.renamed])
    -- Picked entries and Other blocks, for the human (render dir only).
    case [drop 8 f | f <- flags, take 8 f == "--picks="] of
      pf : _ -> do
        there <- doesFileExist pf
        picks <-
          if not there
            then [] <$ say ("no picks file " <> Text.pack pf <> ": nothing picked")
            else map (Text.splitOn "\t") . filter (not . Text.null) . Text.lines <$> Text.IO.readFile pf
        let picked = [e | [m, d] <- picks, e <- es, entryModule e == m, entryId e == d]
            otherMods = [m | [m] <- picks]
            otherBlocks = concatMap (otherBlock pairs result.others) otherMods
        Text.IO.writeFile (renderDir </> (Text.unpack proj <> "-picked.txt")) (Text.unlines (map renderText picked <> map fst otherBlocks))
        Text.IO.writeFile (renderDir </> (Text.unpack proj <> "-picked.html")) (page (map renderHtml picked <> map snd otherBlocks))
        say ("picked entries rendered: " <> tshow (length picked) <> " of " <> tshow (length [() | [_, _] <- picks]) <> ", other blocks " <> tshow (length otherBlocks))
      [] -> pure ()
    -- Affected.
    when wantAffected $ affected say proj out l result
    say ("uptime at end: see run.sh")
    mem <- memLine
    say mem
    readIORef summary >>= Text.IO.writeFile (out </> (if reversed then "summary-reversed.txt" else "summary.txt")) . Text.unlines

-- | An Other changes block: the areas, and the hunk lines outside
-- every unit (text, html).
otherBlock :: [ModPair] -> [Other] -> Text -> [(Text, Text)]
otherBlock pairs others m =
  [ (Text.unlines (title : body), "<section class=entry><p class=first><span class=badge>other</span> <b>" <> escH m <> "</b> " <> escH (Text.intercalate ", " areas) <> "</p><pre>" <> escH (Text.unlines body) <> "</pre></section>")
  | p <- pairs,
    renderModuleId p.mid == m,
    Just b <- [p.base],
    Just h <- [p.head],
    Just (_, bu) <- [b.parsed],
    Just (_, hu) <- [h.parsed],
    let areas = [o.area | o <- others, o.what == m]
        title = "[other] " <> m <> " · " <> Text.intercalate ", " areas
        d = lineDiff KeepWhitespace Pair {head = h.text, base = b.text}
        inUnits mu = Set.fromList (concat [spanLines sp | u <- mu.units, (sp, _) <- u.spans])
        ub = inUnits bu
        uh = inUnits hu
        bl = Text.splitOn "\n" b.text
        hl = Text.splitOn "\n" h.text
        body = walk d.runs 1 1 bl hl
        walk [] _ _ _ _ = []
        walk (r : rs) bi hi bs hs = case r.op of
          Equal -> walk rs (bi + r.count) (hi + r.count) (drop r.count bs) (drop r.count hs)
          Delete ->
            ["- " <> x | (i, x) <- zip [bi ..] (take r.count bs), not (Set.member i ub)]
              <> walk rs (bi + r.count) hi (drop r.count bs) hs
          Insert ->
            ["+ " <> x | (i, x) <- zip [hi ..] (take r.count hs), not (Set.member i uh)]
              <> walk rs bi (hi + r.count) bs (drop r.count hs)
  ]
  where
    escH = Text.replace "<" "&lt;" . Text.replace ">" "&gt;" . Text.replace "&" "&amp;"

memLine :: IO Text
memLine = do
  on <- getRTSStatsEnabled
  if not on
    then pure "max mem: run with +RTS -T"
    else do
      s <- getRTSStats
      pure ("max mem in use: " <> tshow (s.max_mem_in_use_bytes `div` (1024 * 1024)) <> " MiB, max live " <> tshow (s.max_live_bytes `div` (1024 * 1024)) <> " MiB")

page :: [Text] -> Text
page xs =
  Text.unlines $
    [ "<!doctype html><meta charset=utf-8><title>semdiff samples</title>",
      "<style>body{font:14px sans-serif;max-width:60em;margin:1em auto}pre{background:#f6f6f6;padding:.4em;overflow:auto}",
      ".badge{background:#335;color:#fff;padding:0 .4em;border-radius:3px}.flag{background:#eee;padding:0 .4em;border-radius:3px}",
      "del{background:#fdd;text-decoration:none}ins{background:#dfd;text-decoration:none}section{border-top:1px solid #ccc;padding:.5em 0}</style>"
    ]
      <> xs

-- * Affected

affected :: (Text -> IO ()) -> Text -> FilePath -> Loaded -> Result -> IO ()
affected say proj out l result = do
  say "== Affected (batched scan)"
  let es = result.entries
      sigHead =
        Set.fromList [(h.mid, h.unit.declId) | e <- es, e.cls == Signature, Just h <- [e.head]]
      sigNested =
        Set.fromList [(h.mid, d) | e <- es, e.cls == Signature, Just h <- [e.head], d <- h.unit.nested]
      removedBase =
        Set.fromList [(b.mid, b.unit.declId) | e <- es, e.cls == Removed, Just b <- [e.base]]
      oldNames =
        Set.fromList [(b.mid, b.unit.declId) | e <- es, e.moved || e.renamed, Just b <- [e.base]]
      touchedHead = Set.fromList [(h.mid, h.unit.declId) | e <- es, Just h <- [e.head]]
      changedBase = Set.fromList l.changed.base
      headStates = l.states.head
      baseStates = l.states.base
      inputH = ResolveInput {graph = buildModuleGraph l.indexes.head, state = moduleState headStates, memo = Map.empty}
      inputB = ResolveInput {graph = buildModuleGraph l.indexes.base, state = moduleState baseStates, memo = Map.empty}
      touchedBaseKeys = Set.fromList [(b.mid, b.unit.declId) | e <- es, Just b <- [e.base]]
  -- A base user survives if its module is unchanged, or it is on head
  -- with the same key and untouched. Head keys of changed modules:
  headKeyMap <-
    Map.fromList
      <$> sequence
        [ do
            mm <- sideMod "" l.readText.head headStates m
            pure (m, Set.fromList [u.declId | Just s <- [mm], Just (_, mu) <- [s.parsed], u <- mu.units])
        | m <- l.changed.base,
          Map.member m headStates
        ]
  let baseTouched' u@(m, _) =
        m `Set.member` changedBase
          && (u `Set.member` touchedBaseKeys || not (maybe False (Set.member (snd u)) (Map.lookup m headKeyMap)))
      sets =
        [ ("sig-changed ids (head)", sigHead, inputH, headStates, (`Set.member` touchedHead)),
          ("sig-changed + cons/fields/methods (head)", sigHead <> sigNested, inputH, headStates, (`Set.member` touchedHead)),
          ("removed (base)", removedBase, inputB, baseStates, baseTouched'),
          ("removed + moved/renamed old names (base)", removedBase <> oldNames, inputB, baseStates, baseTouched')
        ]
  forM_ sets $ \(name, targets, input, states, touched) -> do
    t0 <- nowMs
    let cold = batchScan input states targets
    _ <- evaluate (length cold.hits + cold.resolvedCount)
    t1 <- nowMs
    let u = usersOf states touched cold.hits
    nUsers <- evaluate (Map.size u.users)
    t2 <- nowMs
    let warm = batchScan ResolveInput {graph = input.graph, state = input.state, memo = cold.memo} states targets
    _ <- evaluate (length warm.hits + warm.resolvedCount)
    t3 <- nowMs
    say
      ( "  "
          <> name
          <> ": targets "
          <> tshow (Set.size targets)
          <> ", candidates "
          <> tshow cold.candidates
          <> ", resolved "
          <> tshow cold.resolvedCount
          <> ", matches "
          <> tshow (length cold.hits)
          <> " (heuristic "
          <> tshow u.heuristicHits
          <> "), entries "
          <> tshow nUsers
          <> (if nUsers > 1000 then " (cap 1000 hit)" else " (under cap 1000)")
          <> ", drops: import/export "
          <> tshow u.dropImportExport
          <> ", self "
          <> tshow u.dropSelf
          <> ", touched "
          <> tshow u.dropTouched
          <> ", no unit "
          <> tshow u.dropNoUnit
          <> "; cold scan "
          <> ms (t1 - t0)
          <> " ms, users "
          <> ms (t2 - t1)
          <> " ms, warm scan "
          <> ms (t3 - t2)
          <> " ms"
      )
    Text.IO.writeFile
      (out </> ("affected-" <> Text.unpack (Text.takeWhile (/= ' ') name) <> "-" <> show (Set.size targets) <> ".tsv"))
      (Text.unlines [proj <> "\t" <> renderModuleId m <> "\t" <> renderId d <> "\t" <> Text.intercalate "," [renderModuleId tm <> "." <> renderId td | (tm, td) <- Set.toList ts] | ((m, d), ts) <- Map.toList u.users])
  mem <- memLine
  say ("  after scans: " <> mem)
  -- Baseline: findReferences one target at a time, on head.
  let targets = Set.toList (sigHead <> sigNested)
      order m = renderModuleId m
  resolver <- newResolver l.indexes.head l.index.head
  _ <- atomically (readStates l.index.head)
  t0 <- nowMs
  let budgetMs = 600000
  (done, total, refSet, capped) <- loop resolver order targets t0 budgetMs 0 0 Set.empty Set.empty
  t1 <- nowMs
  -- The same references as sets: (module, span, target), for the
  -- targets with every result (findReferences keeps the first 1000).
  let inputH' = ResolveInput {graph = buildModuleGraph l.indexes.head, state = moduleState l.states.head, memo = Map.empty}
      batch = batchScan inputH' l.states.head (Set.fromList targets)
      batchSet =
        Set.fromList
          [ (h.user, h.span, h.target)
          | h <- batch.hits,
            not (h.target `Set.member` capped)
          ]
      onlyBatch = Set.size (Set.difference batchSet refSet)
      onlyRefs = Set.size (Set.difference refSet batchSet)
  say
    ( "  baseline vs batched as sets (module, span, target), "
        <> tshow (length targets - Set.size capped)
        <> " targets with all results: batched "
        <> tshow (Set.size batchSet)
        <> ", findReferences "
        <> tshow (Set.size refSet)
        <> ", only batched "
        <> tshow onlyBatch
        <> ", only findReferences "
        <> tshow onlyRefs
    )
  say
    ( "  baseline findReferences loop (sig-changed + nested, head): "
        <> tshow done
        <> " of "
        <> tshow (length targets)
        <> " targets in "
        <> ms (t1 - t0)
        <> " ms, refs "
        <> tshow total
        <> (if done < length targets then ", extrapolated " <> ms ((t1 - t0) * fromIntegral (length targets) / fromIntegral (max 1 done)) <> " ms" else "")
    )
  where
    loop r order ts t0 budget !n !acc refs capped = case ts of
      [] -> pure (n, acc, refs, capped)
      (m, d) : more -> do
        now <- nowMs
        if now - t0 > budget || (n >= 30 && now - t0 > 60000)
          then pure (n, acc, refs, capped)
          else do
            a <- findReferences r order m d
            let new = Set.fromList [(x.match.module_, x.match.span, (m, d)) | x <- a.results]
                full = a.total == length a.results
            loop
              r
              order
              more
              t0
              budget
              (n + 1)
              (acc + a.total)
              (if full then refs <> new else refs)
              (if full then capped else Set.insert (m, d) capped)
