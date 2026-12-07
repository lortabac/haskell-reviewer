-- | A file in several components: entries, notices and others merged
-- (D-387).
module HaskellReviewer.Core.SemanticDiffComponentsTest (tests) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Word (Word32)
import HaskellReviewer.Core.DeclSimilarity (SimToken (..), similarity)
import HaskellReviewer.Core.Decls (Extent, Part (..), PartRole (..), mkExtent)
import HaskellReviewer.Core.Modules (ModuleId (..))
import HaskellReviewer.Core.Names (DeclId (..), DeclNs (..))
import HaskellReviewer.Core.Project
  ( ComponentName (..),
    ModuleName (..),
    PackageName (..),
  )
import HaskellReviewer.Core.RelPath (RelPath, relPathFromSegments)
import HaskellReviewer.Core.SemanticDiff
  ( BothFound (..),
    BothOther (..),
    Change (..),
    ChangedEntry (..),
    DeclRef (..),
    DocsAlso (..),
    Entry (..),
    EntryChange (..),
    Link (..),
    ModuleMove (..),
    ModuleOther (..),
    Notice (..),
    Other (..),
    OtherFound (..),
    SettingsGroup (..),
    SettingsOwner (..),
    SharedKey (..),
    SkippedKind (..),
    UnitKind (..),
  )
import HaskellReviewer.Core.SemanticDiff.Components
  ( MergedEntry (..),
    MergedKey (..),
    MergedModuleOther (..),
    MergedMove (..),
    MergedNotice (..),
    MergedOther (..),
    mergeComponents,
    mergeNotices,
    mergeOthers,
  )
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Core.Span (Col (..), Line (..), Span (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "components"
    [ testCase "the same entry in two modules: once, first place, both modules" $
        mergeComponents
          everywhere
          [changed lib, added lib "g", changed test, added test "g"]
          @?= [ MergedEntry {entry = changed lib, also = also [test] [test]},
                MergedEntry {entry = added lib "g", also = also [] [test]}
              ],
      testCase "three modules, repeats once" $
        mergeComponents
          everywhere
          [removed lib, removed test, removed bench, removed test]
          @?= [MergedEntry {entry = removed lib, also = also [test, bench] []}],
      testCase "another extent: not merged" $ do
        let moved = Removed (refAt test "f" 9)
        mergeComponents everywhere [removed lib, moved]
          @?= [single (removed lib), single moved],
      testCase "another link: not merged" $ do
        let inferred = Changed (pairWith test test sig (Inferred score))
        mergeComponents everywhere [changed lib, inferred]
          @?= [single (changed lib), single inferred],
      testCase "another constructor or change: not merged" $ do
        let body = Changed (pairWith test test (Compared (BodyChanged DocsSame)) ByKey)
        mergeComponents everywhere [changed lib, body, added lib "f"]
          @?= map single [changed lib, body, added lib "f"],
      testCase "moved out of a shared file: the removed copies join the move" $ do
        let move = Changed (pairWith lib loose sig (Inferred score))
        mergeComponents everywhere [move, removed test, removed bench]
          @?= [MergedEntry {entry = move, also = also [test, bench] []}],
      testCase "moved into a shared file: the added copies join the move" $ do
        let move = Changed (pairWith loose lib sig (Inferred score))
        mergeComponents everywhere [added test "f", move]
          @?= [MergedEntry {entry = move, also = also [] [test]}],
      testCase "a removed unit of another extent or module stays" $ do
        let move = Changed (pairWith lib loose sig (Inferred score))
            other = Removed (refAt test "f" 9)
        mergeComponents everywhere [move, other, removed lib]
          @?= [single move, single other, single (removed lib)],
      testCase "a module gone on head: its removed copies stay" $ do
        let body = Changed (pairWith lib lib (Compared (BodyChanged DocsSame)) ByKey)
            noTest = Pair {base = allModules, head = Set.fromList [lib, bench, loose]}
        mergeComponents noTest [body, removed test, Removed (refAt test "g" 9)]
          @?= map single [body, removed test, Removed (refAt test "g" 9)],
      testCase "a module new on head: its added copies stay" $ do
        let body = Changed (pairWith lib lib (Compared (BodyChanged DocsSame)) ByKey)
            noTest = Pair {base = Set.fromList [lib, bench, loose], head = allModules}
        mergeComponents noTest [body, added test "f"]
          @?= map single [body, added test "f"],
      testCase "a move: base modules merge, one head module" $ do
        let move m = Changed (pairWith m loose sig ByKey)
        mergeComponents everywhere [move lib, move test]
          @?= [MergedEntry {entry = move lib, also = also [test] []}],
      testCase "others: module lines merge, the rest as is" $ do
        let outside m = ModuleOther {module_ = m, found = both}
            gone m = ModuleOther {module_ = m, found = OnlyBase path}
            settings = SettingsOnly settingsGroup
            inModule o ms = MergedInModule MergedModuleOther {other = o, also = ms}
        let input =
              [ InModule (outside lib),
                InModule (gone lib),
                settings,
                InModule (outside test),
                settings
              ]
        mergeOthers input
          @?= [ inModule (outside lib) [test],
                inModule (gone lib) [],
                MergedSettings settingsGroup,
                MergedSettings settingsGroup
              ],
      testCase "notices: shared keys and module moves merge, skipped kinds as is" $ do
        let sharedKey m c = SharedKey {module_ = m, id = Named DVal "f", count = Pair c c}
            key m c = SharedKeys (sharedKey m c)
            moveOf b h =
              ModuleMoved
                ModuleMove
                  { base = b,
                    head = h,
                    entries = pairWith b h MovedOrRenamedOnly ByKey :| []
                  }
            skipped = RenamesSkipped SkippedKind {kind = ValueUnit, count = Pair 1 1}
            -- Every module of the test is in src/A.hs.
            paths _ = Pair {base = Just path, head = Just path}
        mergeNotices
          paths
          [ key lib 2,
            key test 2,
            key bench 3,
            skipped,
            skipped,
            moveOf lib loose,
            moveOf test loose
          ]
          @?= [ MergedSharedKeys MergedKey {key = sharedKey lib 2, also = [test]},
                MergedSharedKeys MergedKey {key = sharedKey bench 3, also = []},
                MergedSkipped SkippedKind {kind = ValueUnit, count = Pair 1 1},
                MergedSkipped SkippedKind {kind = ValueUnit, count = Pair 1 1},
                MergedModuleMove
                  MergedMove
                    { move =
                        ModuleMove
                          { base = lib,
                            head = loose,
                            entries = pairWith lib loose MovedOrRenamedOnly ByKey :| []
                          },
                      also = also [test] []
                    }
              ]
    ]
  where
    single e = MergedEntry {entry = e, also = also [] []}
    everywhere = Pair {base = allModules, head = allModules}
    allModules = Set.fromList [lib, test, bench, loose]
    settingsGroup = SettingsGroup {owner = LooseModules, count = 1}
    also b h = Pair {base = b, head = h}
    both = Both BothOther {paths = Pair {base = path, head = path}, found = OtherTooSlow}
    score = similarity (map Word ["a", "b"]) (map Word ["a", "b"])

lib, test, bench, loose :: ModuleId
lib = ComponentModule (PackageName "p") Lib (ModuleName "A")
test = ComponentModule (PackageName "p") (Test "t") (ModuleName "A")
bench = ComponentModule (PackageName "p") (Bench "b") (ModuleName "A")
loose = LooseModule path

path :: RelPath
path = case relPathFromSegments ["src", "A.hs"] of
  Just p -> p
  Nothing -> error "path"

extentAt :: Word32 -> Extent
extentAt l =
  mkExtent
    (Part {span = Span (Line l) (Col 1) (Line (l + 1)) (Col 5), role = HeadPart} :| [])

ref :: ModuleId -> Text -> DeclRef
ref m n = refAt m n 3

refAt :: ModuleId -> Text -> Word32 -> DeclRef
refAt m n l =
  DeclRef
    { module_ = m,
      path = path,
      id = Named DVal n,
      kind = ValueUnit,
      extent = extentAt l
    }

sig :: EntryChange
sig = Compared (SignatureChanged DocsSame)

-- | f, from a module to a module.
pairWith :: ModuleId -> ModuleId -> EntryChange -> Link -> ChangedEntry
pairWith b h c l = ChangedEntry {base = ref b "f", head = ref h "f", change = c, link = l}

changed, removed :: ModuleId -> Entry
changed m = Changed (pairWith m m sig ByKey)
removed m = Removed (ref m "f")

added :: ModuleId -> Text -> Entry
added m n = Added (ref m n)
