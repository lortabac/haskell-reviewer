module Bench.ChangesTest (tests) where

import Bench.Changes
  ( AffectedAnswer (..),
    AffectedReady (..),
    ChangeEntry (..),
    ChangeRef (..),
    ChangesAnswer (..),
    ChangesKind (..),
    ChangesReady (..),
    DeclCandidate (..),
    Pending (..),
    RenamesSkipped (..),
    declCandidates,
    inferredCount,
    maxDeclLines,
    movedCount,
    parseAffectedAnswer,
    parseChangesAnswer,
    parseChangesKind,
    renamedCount,
  )
import Bench.DiffAnswer (DiffKind (..), parseDiffAnswer)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

-- Tests run from the package dir.
fixture :: FilePath -> IO BS.ByteString
fixture name = BS.readFile ("../fixtures/api/" <> name)

readyFixture :: IO ChangesReady
readyFixture = do
  body <- fixture "changes.cbor"
  case parseChangesAnswer body of
    Right (ChangesReadyAnswer a) -> pure a
    other -> assertFailure ("not ready: " <> show other)

ref :: Text -> Text -> Int -> Int -> ChangeRef
ref p i a b =
  ChangeRef {modules = ["M"], path = Just p, declId = i, firstLine = a, lastLine = b}

entry :: Maybe ChangeRef -> Maybe ChangeRef -> ChangeEntry
entry b h =
  ChangeEntry
    { change = "body",
      moved = False,
      renamed = False,
      linkKind = Just "by-key",
      base = b,
      head = h
    }

ready :: [ChangeEntry] -> [ChangeEntry] -> ChangesReady
ready es ms =
  ChangesReady
    { entries = es,
      moveEntries = ms,
      notices = 0,
      others = 0,
      renamesSkipped = []
    }

ids :: [DeclCandidate] -> [Text]
ids = map (.declId)

tests :: TestTree
tests =
  testGroup
    "Bench.Changes"
    [ testCase "a ready answer: counts, flags, move entries, skipped renames" $ do
        a <- readyFixture
        length a.entries @?= 10
        length a.moveEntries @?= 1
        (a.notices, a.others) @?= (3, 14)
        (renamedCount a, movedCount a, inferredCount a) @?= (1, 2, 1)
        a.renamesSkipped
          @?= [RenamesSkipped {unitKind = "value", base = 1200, head = 1300}],
      testCase "only the kind" $ do
        full <- fixture "changes.cbor"
        parseChangesKind full @?= Right KindReady
        body <- fixture "changes-pending.cbor"
        parseChangesKind body @?= Right (KindPending Pending {ready = 12, total = 40}),
      testCase "a pending answer" $ do
        body <- fixture "changes-pending.cbor"
        parseChangesAnswer body
          @?= Right (ChangesPending Pending {ready = 12, total = 40}),
      testCase "decl candidates of the fixture: both sides, move entries too" $ do
        a <- readyFixture
        let cs = declCandidates a
        -- Same size: by head path, then id.
        ids cs
          @?= ["inst:Show:T a"]
          <> replicate 5 "val:f"
          <> ["val:m", "pat:Q", "type:F"]
        case cs of
          c : _ -> do
            (c.moduleRef, c.line, c.baseLines, c.headLines) @?= ("Defs", 3, 5, 5)
            c.change @?= "moved-or-renamed"
          [] -> assertFailure "no candidate"
        -- The module-move entry asks with head's first module.
        [c.moduleRef | c <- cs, c.declId == "type:F"] @?= ["Unlisted"],
      testCase "decl candidates: both sides needed" $
        ids
          ( declCandidates
              ( ready
                  [ entry Nothing (Just (ref "a" "added" 1 9)),
                    entry (Just (ref "a" "removed" 1 9)) Nothing,
                    entry (Just (ref "a" "both" 1 2)) (Just (ref "a" "both" 1 2))
                  ]
                  []
              )
          )
          @?= ["both"],
      testCase "decl candidates: over 400 lines on a side is out, 400 is in" $ do
        maxDeclLines @?= 400
        let e i b h = entry (Just (ref "a" i 1 b)) (Just (ref "a" i 1 h))
        let es = [e "big" 401 1, e "bigHead" 1 401, e "max" 400 400]
        ids (declCandidates (ready es []))
          @?= ["max"],
      testCase "decl candidates: largest by base + head, then path, then id" $ do
        let e p i b h = entry (Just (ref p i 1 b)) (Just (ref p i 1 h))
        ids
          ( declCandidates
              ( ready
                  [e "b" "x" 5 5, e "a" "z" 5 5, e "a" "y" 5 5, e "c" "w" 20 1]
                  [e "a" "m" 1 1]
              )
          )
          @?= ["w", "y", "z", "x", "m"],
      testCase "decl answers: a line diff, too slow, added" $ do
        let kind name = parseDiffAnswer <$> fixture name
        kind "changes-decl.cbor" >>= (@?= Right LineDiff)
        kind "changes-decl-too-slow.cbor" >>= (@?= Right DiffTooSlow)
        -- All inserts: never picked, one side is missing.
        kind "changes-decl-added.cbor" >>= (@?= Right LineDiff),
      testCase "an Affected answer" $ do
        body <- fixture "changes-affected.json"
        parseAffectedAnswer body
          @?= Right
            (AffectedReadyAnswer AffectedReady {partial = True, total = 4, shown = 2}),
      testCase "a pending Affected answer" $ do
        body <- fixture "changes-affected-pending.json"
        parseAffectedAnswer body
          @?= Right (AffectedPending Pending {ready = 12, total = 40})
    ]
