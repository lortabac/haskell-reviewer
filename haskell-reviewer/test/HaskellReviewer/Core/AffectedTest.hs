-- | Affected's list (Note [Affected] in
-- "HaskellReviewer.Core.SemanticDiff.Affected"): the cap, merging
-- across components and sides, the order, and partial scans.
--
-- In the "Parsing" group: the scan runs over the resolution warm-up
-- project (Q-RTS-BLACKHOLE).
module HaskellReviewer.Core.AffectedTest (tests) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import HaskellReviewer.Core.Decls (Extent, Part (..), PartRole (..), mkExtent)
import HaskellReviewer.Core.ModuleModel (ParsedModule (..))
import HaskellReviewer.Core.Modules (ModuleId (..))
import HaskellReviewer.Core.NameTable (NameEntry (..), moduleNames)
import HaskellReviewer.Core.Names (DeclId (..), DeclNs (..))
import HaskellReviewer.Core.Project
  ( ComponentName (..),
    ModuleName (..),
    PackageName (..),
  )
import HaskellReviewer.Core.References (RefTarget (..), ScanAnswer (..))
import HaskellReviewer.Core.RelPath (RelPath)
import HaskellReviewer.Core.Resolve
  ( ModuleState (..),
    ParsedInput (..),
    ResolveInput (..),
  )
import HaskellReviewer.Core.ResolveWarmUp (resolveWarmUpInput, resolveWarmUpModules)
import HaskellReviewer.Core.SemanticDiff (UnitKind (..))
import HaskellReviewer.Core.SemanticDiff.Affected
  ( AffectedList (..),
    AffectedUser (..),
    EntryKey (..),
    ListInput (..),
    NamedUse (..),
    ScanSide (..),
    SideUsers (..),
    Use (..),
    User (..),
    UserUse (..),
    Why (..),
    affectedList,
    noUsers,
  )
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Core.Span (Col (..), Line (..), Span (..))
import HaskellReviewer.Session.Index (SlotState (..))
import HaskellReviewer.Session.Resolve (scanIn, warmUpStates)
import IndexSupport (rel)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Affected"
    [ testCase "the cap: total counts all, the first in order are shown" $ do
        let found =
              sideOf [one modA "a" 5, one modB "b" 1, one modA "c" 2]
            l = listOf 2 False found noUsers
        l.total @?= 3
        map name l.users @?= ["c", "a"],
      testCase "order: module id, first line, rendered id" $ do
        let found =
              sideOf [one modB "x" 1, one modA "z" 3, one modA "y" 3]
            l = listOf 10 False found noUsers
        map name l.users @?= ["y", "z", "x"],
      testCase "a file in two components: one user, both modules" $ do
        let found = sideOf [user modA "f" 2 [exact], user testA "f" 2 [exact]]
            l = listOf 10 False found noUsers
        map (NonEmpty.toList . (.modules)) l.users @?= [[modA, testA]]
        l.total @?= 1
        -- The same name through each copy: once.
        map (length . (.uses)) l.users @?= [1],
      testCase "found on both sides: one user on head, head's uses first" $ do
        let h = sideOf [user modA "f" 2 [exact]]
            b = sideOf [userWith modA "f" 2 (useOf "gone" WhyRemoved 3 False :| [])]
            l = listOf 10 False h b
        l.total @?= 1
        map (.side) l.users @?= [ScanHead]
        map (map useName . NonEmpty.toList . (.uses)) l.users @?= [["sig", "gone"]]
        map (.line) l.users @?= [Line 4],
      testCase "only on base: a base user" $ do
        let b = sideOf [userWith modB "g" 1 (useOf "gone" WhyRemoved 2 False :| [])]
            l = listOf 10 False noUsers b
        map (.side) l.users @?= [ScanBase],
      testCase "a guess: every use heuristic" $ do
        let guessed = useOf "sig" WhySignature 4 True
            found =
              sideOf
                [ userWith modA "all" 1 (guessed :| [guessed]),
                  userWith modB "some" 1 (guessed :| [useOf "sig" WhySignature 6 False])
                ]
            l = listOf 10 False found noUsers
        map (\u -> (name u, u.guess)) l.users @?= [("all", True), ("some", False)],
      testCase "partial: passed through" $ do
        let l = listOf 10 True noUsers noUsers
        (l.partial, l.total) @?= (True, 0),
      testCase "the scan is partial when a slot is pending" $ do
        let done = Map.filter isDone warmUpStates
            targets = Set.fromList (take 3 warmUpNames)
            scan states =
              (scanIn resolveWarmUpInput.graph states Map.empty targets).partial
        scan done @?= False
        scan (Map.insert (fst (Map.findMin done)) Pending done) @?= True
    ]

-- * Building users

modA, modB, testA :: ModuleId
modA = ComponentModule (PackageName "p") Lib (ModuleName "A")
modB = ComponentModule (PackageName "p") Lib (ModuleName "B")
testA = ComponentModule (PackageName "p") (Test "t") (ModuleName "A")

-- | The list, with this limit and partial flag, from head's and base's
-- users.
listOf :: Int -> Bool -> SideUsers -> SideUsers -> AffectedList
listOf n p h b =
  affectedList
    ListInput {limit = n, paths = paths, partial = p, found = Pair {head = h, base = b}}

-- | The library's A and the test-suite's A are one file.
paths :: Pair (ModuleId -> Maybe RelPath)
paths = Pair {head = pathOf, base = pathOf}
  where
    pathOf m
      | m == modB = Just (rel "src/B.hs")
      | otherwise = Just (rel "src/A.hs")

sideOf :: [(RefTarget, User)] -> SideUsers
sideOf us = SideUsers {users = Map.fromList us, drops = noUsers.drops}

-- | A value user at this line, with these uses.
user :: ModuleId -> Text -> Int -> [Bool -> UserUse] -> (RefTarget, User)
user m n l us = userWith m n l (NonEmpty.fromList [u False | u <- us])

-- | A value user at this line, using A.sig once.
one :: ModuleId -> Text -> Int -> (RefTarget, User)
one m n l = user m n l [exact]

userWith :: ModuleId -> Text -> Int -> NonEmpty UserUse -> (RefTarget, User)
userWith m n l us =
  ( RefTarget {module_ = m, decl = Named DVal n},
    User {kind = ValueUnit, extent = extentAt l, uses = us}
  )

-- | A use of A.sig at line 4.
exact :: Bool -> UserUse
exact = useOf "sig" WhySignature 4

useOf :: Text -> Why -> Int -> Bool -> UserUse
useOf n w l h =
  UserUse
    { target = RefTarget {module_ = modA, decl = Named DVal n},
      use = Use {why = w, entry = entry},
      line = Line (fromIntegral l),
      heuristic = h
    }
  where
    entry = EntryKey {side = ScanHead, module_ = modA, decl = Named DVal n}

extentAt :: Int -> Extent
extentAt l =
  mkExtent (Part {span = Span at (Col 1) at (Col 5), role = BodyPart} :| [])
  where
    at = Line (fromIntegral l)

name :: AffectedUser -> Text
name u = case u.id of
  Named _ n -> n
  _ -> ""

useName :: NamedUse -> Text
useName n = case n.target.decl of
  Named _ x -> x
  _ -> ""

-- * The scan

isDone :: SlotState -> Bool
isDone = \case
  Pending -> False
  Parsing -> False
  _ -> True

-- | Some names of the warm-up project.
warmUpNames :: [RefTarget]
warmUpNames =
  [ RefTarget {module_ = i, decl = e.decl}
  | i <- resolveWarmUpModules,
    ModuleParsed p <- [resolveWarmUpInput.state i],
    e <- moduleNames p.parsed.declarations
  ]
