-- | Instance keys (D-20) and the orphan rule.
module HaskellReviewer.Core.InstanceKeyTest (tests) where

import Data.Containers.ListUtils (nubOrd)
import Data.List (sort)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import HaskellReviewer.Core.Decls
  ( DataBody (..),
    Decl (..),
    DeclInfo (..),
    DerivedClass (..),
    DerivingClause (..),
    FamInstDecl (..),
    FamInstForm (..),
    InstanceBody (..),
    InstanceDecl (..),
    InstanceForm (..),
    NewtypeBody (..),
    OpenFamilyBody (..),
    TypeDecl (..),
    TypeForm (..),
  )
import HaskellReviewer.Core.ModuleModel (ModuleParse (..), ParsedModule (..))
import HaskellReviewer.Core.Names
  ( DeclId (..),
    InstanceKey (..),
    headText,
    keyHead,
    renderDeclId,
  )
import HaskellReviewer.Core.Parser (defaultParseSettings, parseSource)
import HaskellReviewer.Core.Parser.InstanceKey
  ( Arrow (..),
    ForallVis (..),
    KName (..),
    KeyType (..),
    Locals (..),
    RenamedHead (..),
    TupleSort (..),
    derivedArity,
    isOrphan,
    renameKeyNames,
    renderArgs,
    unqualifiedKey,
  )
import HaskellReviewer.Core.Project (ModuleName (..))
import Hedgehog (Gen, Property, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "Instance keys"
    [ testCase "variables renamed in order of first appearance" $ do
        keys "instance Show (Maybe b)" @?= ["inst:Show:Maybe a"]
        keys "instance C (T b a) (a, b)" @?= ["inst:C:(T a b) (b, a)"]
        keys "instance forall s m. Monad m => MonadState s (StateT s m)"
          @?= ["inst:MonadState:a (StateT a b)"],
      testCase "one argument as is, several in argument position" $ do
        keys "instance C (Maybe a)" @?= ["inst:C:Maybe a"]
        keys "instance C [x] (Maybe y)" @?= ["inst:C:[a] (Maybe b)"]
        keys "instance C Int" @?= ["inst:C:Int"]
        keys "instance C" @?= ["inst:C:"],
      testCase "source parens don't count" $
        keys "instance C ((Maybe) (a))" @?= ["inst:C:Maybe a"],
      testCase "operators: infix, prefix, nested" $ do
        keys "instance C (a :+: b)" @?= ["inst:C:a :+: b"]
        keys "instance C ((:+:) a b)" @?= ["inst:C:a :+: b"]
        keys "instance C ((:+:) a)" @?= ["inst:C:(:+:) a"]
        keys "instance C (a :+: b :*: c)" @?= ["inst:C:a :+: (b :*: c)"]
        keys "instance C ((a :+: b) :*: c)" @?= ["inst:C:(a :+: b) :*: c"]
        keys "instance C (Maybe a :+: b)" @?= ["inst:C:Maybe a :+: b"]
        keys "instance a ~~ b" @?= ["inst:~~:a b"],
      testCase "functions" $ do
        keys "instance C (a -> b)" @?= ["inst:C:a -> b"]
        keys "instance C ((a -> b) -> c)" @?= ["inst:C:(a -> b) -> c"]
        keys "instance D (a -> b) c" @?= ["inst:D:(a -> b) c"],
      testCase "built-ins written prefix" $ do
        keys "instance C ((->) a b)" @?= ["inst:C:a -> b"]
        keys "instance C (((->) a b) -> c)" @?= ["inst:C:(a -> b) -> c"]
        keys "instance C ((->) a)" @?= ["inst:C:(->) a"]
        keys "instance C (->)" @?= ["inst:C:(->)"]
        keys "instance C ((,) a b)" @?= ["inst:C:(a, b)"]
        keys "instance C ((,,) a)" @?= ["inst:C:(,,) a"]
        keys "instance C (,)" @?= ["inst:C:(,)"]
        keys "instance C ([] a)" @?= ["inst:C:[a]"]
        keys "instance C []" @?= ["inst:C:[]"]
        keys "instance C ((#,#) a b)" @?= ["inst:C:(# a, b #)"]
        -- A user's own List is a plain name.
        keys "instance C (List a)" @?= ["inst:C:List a"],
      testCase "lists, tuples, promoted, literals" $ do
        keys "instance C [Maybe a]" @?= ["inst:C:[Maybe a]"]
        keys "instance C ()" @?= ["inst:C:()"]
        keys "instance C (a, b)" @?= ["inst:C:(a, b)"]
        keys "instance C (# a, b #)" @?= ["inst:C:(# a, b #)"]
        keys "instance C '[] '[a, b]" @?= ["inst:C:'[] '[a, b]"]
        keys "instance C '(a, b) 'True" @?= ["inst:C:'(a, b) 'True"]
        keys "instance C 1 \"s\"" @?= ["inst:C:1 \"s\""]
        keys "instance C ('(:) a b)" @?= ["inst:C:a ': b"],
      testCase "unknown qualifiers kept, kind applications dropped" $ do
        keys "instance M.C (M.T a)" @?= ["inst:M.C:M.T a"]
        keys "instance C (Proxy @k a)" @?= ["inst:C:Proxy a"]
        keys "instance C (Proxy (a :: k))" @?= ["inst:C:Proxy (a :: b)"],
      testCase "qualifiers: an alias is its import's module" $ do
        inModule "import qualified Data.OpenApi as S\ninstance S.ToSchema T"
          @?= ["inst:Data.OpenApi.ToSchema:T"]
        inModule "import Data.OpenApi as S\ninstance S.ToSchema T"
          @?= ["inst:Data.OpenApi.ToSchema:T"]
        inModule "import qualified Data.OpenApi\ninstance Data.OpenApi.ToSchema T"
          @?= ["inst:Data.OpenApi.ToSchema:T"]
        inModule "import Data.OpenApi\ninstance Data.OpenApi.ToSchema T"
          @?= ["inst:Data.OpenApi.ToSchema:T"]
        -- Bare stays bare, whatever the imports.
        inModule "import Data.OpenApi as S\ninstance ToSchema T"
          @?= ["inst:ToSchema:T"],
      testCase "qualifiers: own module bare, unknown and shared as written" $ do
        inModule "instance Show M.T" @?= ["inst:Show:T"]
        inModule "instance Show N.T" @?= ["inst:Show:N.T"]
        inModule
          "import qualified Data.OpenApi as S\nimport qualified Deriving.Swagger as S\n\
          \instance S.ToSchema T"
          @?= ["inst:S.ToSchema:T"]
        -- The same module twice is not shared.
        inModule
          "import Data.Map (Map)\nimport qualified Data.Map as Map\n\
          \instance C (Map.Map a b)"
          @?= ["inst:C:Data.Map.Map a b"]
        -- An import aliased as this module: shared.
        inModule "import qualified N as M\ninstance Show M.T" @?= ["inst:Show:M.T"],
      testCase "qualifiers: class, head types, families, operators, ticks" $ do
        inModule
          "import qualified A.B as X\nimport qualified C as Y\n\
          \instance X.C (Y.T a) [X.U]"
          @?= ["inst:A.B.C:(C.T a) [A.B.U]"]
        inModule "import qualified A as X\ntype instance X.F (X.T a) = a"
          @?= ["inst:A.F:A.T a"]
        inModule "import qualified A as X\ninstance C (a X.:+: b)"
          @?= ["inst:C:a A.:+: b"]
        inModule "import qualified A as X\ninstance C ((X.:+:) a)"
          @?= ["inst:C:(A.:+:) a"]
        inModule "import qualified A as X\ninstance a X.~~ b"
          @?= ["inst:A.~~:a b"]
        inModule "import qualified A as X\ninstance C (P 'X.Z)"
          @?= ["inst:C:P 'A.Z"],
      testCase "qualifiers: deriving clause and standalone deriving agree" $ do
        inModule "import qualified A as X\nderiving instance X.C T"
          @?= ["inst:A.C:T"]
        derivedIn "import qualified A as X\ndata T = T deriving (X.C)"
          @?= ["inst:A.C:T"]
        derivedIn "import qualified A as X\ndata T = T deriving (X.D X.U)"
          @?= ["inst:A.D:A.U T"],
      testCase "qualifiers: a data instance's deriving clause, qualified family" $ do
        derivedIn
          "import qualified A as X\ndata instance X.F (X.T a) = D deriving (Show)"
          @?= ["inst:Show:A.F (A.T a)"]
        inModule "import qualified A as X\nderiving instance Show (X.F (X.T a))"
          @?= ["inst:Show:A.F (A.T a)"],
      testCase "qualifiers: two types of one name are two keys" $
        inModule
          "import qualified A\nimport qualified B\n\
          \instance Show A.T\ninstance Show B.T"
          @?= ["inst:Show:A.T", "inst:Show:B.T"],
      testCase "qualifiers: a local family lists no family of another module" $
        familyInstances
          "module M where\nimport qualified Other\ntype family Elem a\n\
          \type instance Elem Int = Int\ntype instance Other.Elem Bool = Int\n\
          \type instance M.Elem Char = Int"
          @?= [("type:Elem", ["inst:Elem:Int", "inst:Elem:Char"])],
      testCase "qualifiers: labels as written" $ do
        labels "import qualified A as X\ninstance X.C (X.T a)"
          @?= ["instance X.C (X.T a)"]
        derivedLabels
          "import qualified A as X\ndata instance X.F Int = D deriving (X.C)"
          @?= ["instance X.C (X.F Int)"]
        derivedLabels "import qualified A as X\ndata T = T deriving (X.C)"
          @?= ["instance X.C T"],
      testCase "qualifiers: removed" $ do
        unqualified "inst:Data.OpenApi.ToSchema:A.T (B.C.U a)"
          @?= "inst:ToSchema:T (U a)"
        unqualified "inst:C:a A.:+: (A.B.:*: b)" @?= "inst:C:a :+: (:*: b)"
        unqualified "inst:C:P 'A.Z \"A.B\" '.'" @?= "inst:C:P 'Z \"A.B\" '.'"
        unqualified "inst:C:a . b" @?= "inst:C:a . b",
      testCase "family instances" $ do
        keys "type instance F [a] = a" @?= ["inst:F:[a]"]
        keys "type instance F a (f a) = a" @?= ["inst:F:a (b a)"]
        keys "data instance D (Maybe a) = D" @?= ["inst:D:Maybe a"],
      testCase "deriving clauses: arity table, clamped" $ do
        derived "data T a b = T deriving (Eq, Functor, Bifunctor)"
          @?= ["inst:Eq:T a b", "inst:Functor:T a", "inst:Bifunctor:T"]
        derived "data Z = Z deriving (Functor, Bifunctor)"
          @?= ["inst:Functor:Z", "inst:Bifunctor:Z"]
        derived "newtype App a = App a deriving newtype (MonadState S)"
          @?= ["inst:MonadState:S App"]
        derived "data T s = T deriving (C s)" @?= ["inst:C:a (T a)"]
        derived "data a :+: b = L deriving (Eq)" @?= ["inst:Eq:a :+: b"]
        derived "data instance D [a] b = D deriving (Show, Functor)"
          @?= ["inst:Show:D [a] b", "inst:Functor:D [a]"],
      testCase "deriving clause and standalone deriving agree" $ do
        derived "newtype App a = App a deriving newtype (MonadThrow, Eq1, Arrow)"
          @?= ["inst:MonadThrow:App", "inst:Eq1:App", "inst:Arrow:App"]
        keys "deriving newtype instance MonadThrow App" @?= ["inst:MonadThrow:App"],
      testCase "arity table" $
        map
          derivedArity
          ["Show", "Functor", "MonadState", "MonadUnliftIO", "Bifunctor", "Eq2"]
          @?= [0, 1, 1, 1, 2, 2],
      testCase "renaming past z" $
        Text.words (renderArgs [KVar ("v" <> Text.pack (show i)) | i <- [1 .. 30 :: Int]])
          @?= map Text.singleton ['a' .. 'z'] <> ["a1", "b1", "c1", "d1"],
      testCase "orphans: local, qualified by this module, by another" $ do
        let locals =
              Locals
                { self = ModuleName "M",
                  types = Set.fromList ["T"],
                  constructors = Set.fromList ["A"]
                }
            name q n p = KName {qualifier = ModuleName <$> q, occ = n, promoted = p}
            con q n = name q n False
            show_ = con Nothing "Show"
        isOrphan locals show_ [KCon (con Nothing "T")] @?= False
        isOrphan locals show_ [KCon (con (Just "M") "T")] @?= False
        isOrphan locals show_ [KCon (con (Just "N") "T")] @?= True
        isOrphan locals show_ [KApp (KCon (con Nothing "Maybe")) [KVar "a"]] @?= True
        isOrphan locals (con Nothing "T") [KVar "a"] @?= False
        -- A constructor counts only when ticked.
        isOrphan locals show_ [KCon (name Nothing "A" True)] @?= False
        isOrphan locals show_ [KCon (con Nothing "A")] @?= True,
      testCase "orphans: parsed" $
        orphans
          ( "module M where\nimport qualified N\ndata T = T\ntype S = Int\n\
            \instance Show T\ninstance Show M.T\ninstance Show N.T\n\
            \instance Show S\ninstance Show (Maybe Int)\n\
            \type instance F T = Int\ntype instance F Int = Int"
          )
          @?= [ ("inst:Show:T", False),
                ("inst:Show:T", False),
                ("inst:Show:N.T", True),
                ("inst:Show:S", False),
                ("inst:Show:Maybe Int", True),
                ("inst:F:T", False),
                ("inst:F:Int", True)
              ],
      testCase "orphans: a constructor named like an imported type" $
        orphans
          "module M where\nimport Data.Text (Text)\ndata V = Text Text\n\
          \instance Pretty Text\ninstance Pretty (P 'Text)"
          @?= [("inst:Pretty:Text", True), ("inst:Pretty:P 'Text", False)],
      testCase "orphans: type data constructors are types" $
        orphans
          "{-# LANGUAGE TypeData #-}\nmodule M where\n\
          \type data K = KA\ninstance C KA"
          @?= [("inst:C:KA", False)],
      testCase "deriving: closed class arguments, same key as printed whole" $
        derived "data T a b = T deriving (MonadState S, C (M.X Int) [Y], Functor)"
          @?= [ "inst:MonadState:S (T a)",
                "inst:C:(M.X Int) [Y] (T a b)",
                "inst:Functor:T a"
              ],
      testCase "labels: variables as written, every argument in argument position" $ do
        labels "instance MonadState s (State s)" @?= ["instance MonadState s (State s)"]
        labels "instance forall s. Show s => C (Maybe s)" @?= ["instance C (Maybe s)"]
        labels "instance C [x] (a, b) Int" @?= ["instance C [x] (a, b) Int"]
        labels "instance (:+:) a b" @?= ["instance (:+:) a b"]
        labels "instance a :+: b" @?= ["instance (:+:) a b"]
        labels "instance C" @?= ["instance C"]
        labels "deriving instance M.C (M.T a)" @?= ["instance M.C (M.T a)"]
        labels "type instance F [a] = a" @?= ["type instance F [a]"]
        labels "data instance F a = D" @?= ["data instance F a"]
        labels "newtype instance F a = D a" @?= ["newtype instance F a"],
      testCase "labels: derived, type name only" $
        derivedLabels "data T a = T deriving (Show, MonadState S)"
          @?= ["instance Show T", "instance MonadState S T"],
      testCase "labels: derived on data instances, family and arguments" $ do
        derivedLabels "data instance F (Maybe a) = D a deriving (Show, Eq)"
          @?= ["instance Show (F (Maybe a))", "instance Eq (F (Maybe a))"]
        derivedLabels "newtype instance F Int = N Int deriving newtype (Num)"
          @?= ["instance Num (F Int)"]
        derivedLabels
          "data instance D (Maybe a) b = D1 a b deriving (Functor, Show)"
          @?= ["instance Functor (D (Maybe a))", "instance Show (D (Maybe a) b)"]
        derivedLabels "data instance F a = D deriving (Show)"
          @?= ["instance Show (F a)"]
        derivedLabels
          ( "class K a where\n  data A a\n\
            \instance K Int where\n  data A Int = B deriving (Eq)"
          )
          @?= ["instance Eq (A Int)"],
      testCase "labels: literals decoded, splice class, empty unboxed tuple" $ do
        labels "instance C \"\955x\" 'y' 3" @?= ["instance C \"\955x\" 'y' 3"]
        keys "instance C \"\955x\"" @?= ["inst:C:\"\\955x\""]
        labels "instance C \"\\t\\SOH\" '\\n' 0x10"
          @?= ["instance C \"\\t\\SOH\" '\\n' 16"]
        labels "instance $(t) Int" @?= ["instance $(..) Int"]
        labels "instance C (# #)" @?= ["instance C (# #)"],
      testCase "orphans: no module line is Main" $
        orphans "data T = T\ninstance Show Main.T\ninstance Show N.T"
          @?= [("inst:Show:T", False), ("inst:Show:N.T", True)],
      testCase "renamed keys: names replaced, the old ones listed" $ do
        renamed [("Foo", "Bar")] "Maybe Foo" @?= Just ("Maybe Bar", ["Foo"])
        renamed [("Foo", "Bar")] "(Foo, Foo)" @?= Just ("(Bar, Bar)", ["Foo"])
        renamed [("Foo", "Bar")] "'[a, 'Foo]" @?= Just ("'[a, 'Bar]", ["Foo"])
        renamed [("Foo", "Bar"), ("Baz", "Qux")] "Baz (Foo a)"
          @?= Just ("Qux (Bar a)", ["Baz", "Foo"]),
      testCase "renamed keys: longer names, literals and variables stay" $ do
        renamed [("Foo", "Bar")] "FooBar" @?= Nothing
        renamed [("Foo", "Bar")] "Foo' Foo# M" @?= Nothing
        renamed [("Foo", "Bar")] "C \"Foo\" \"a\\\"Foo\"" @?= Nothing
        renamed [("Fo", "Ba")] "C 'F' '\\'' 'Fo'" @?= Nothing
        renamed [("Foo", "Bar")] "a b" @?= Nothing
        renamed [] "Foo" @?= Nothing,
      testCase "renamed keys: operators, infix and prefix" $ do
        renamed [(":+:", ":*:")] "a :+: b" @?= Just ("a :*: b", [":+:"])
        renamed [(":+:", ":*:")] "(:+:) a" @?= Just ("(:*:) a", [":+:"])
        renamed [(":+:", ":*:")] "a ':+: b" @?= Just ("a ':*: b", [":+:"])
        renamed [(":+:", ":*:")] "a :+:: b" @?= Nothing
        renamed [("+", "-")] "a -> b" @?= Nothing,
      testCase "renamed keys: qualifiers copied, not looked up" $ do
        renamed [("Foo", "Bar")] "Foo.Foo" @?= Just ("Foo.Bar", ["Foo"])
        renamed [("User", "Person")] "Wire.API.User.T" @?= Nothing
        renamed [("User", "Person")] "Maybe A.User" @?= Just ("Maybe A.Person", ["User"])
        renamed [(":+:", ":*:")] "a M.:+: b" @?= Just ("a M.:*: b", [":+:"])
        renamed [(":+:", ":*:"), ("M", "N")] "(M.:+:) a" @?= Just ("(M.:*:) a", [":+:"]),
      testCase "renamed keys: a swap" $
        renamed [("Foo", "Bar"), ("Bar", "Foo")] "Either Foo Bar"
          @?= Just ("Either Bar Foo", ["Foo", "Bar"]),
      testProperty "renamed keys: as if the tree was renamed" propRenamedKeys,
      testProperty "qualifiers removed: as if the tree had none" propUnqualified
    ]

-- | 'renameKeyNames' on a head's text: the new text and the old names.
renamed :: [(Text, Text)] -> Text -> Maybe (Text, [Text])
renamed names t = case renameKeyNames (Map.fromList names) (keyHead t) of
  Just r -> Just (headText r.head, NonEmpty.toList r.hits)
  Nothing -> Nothing

-- | 'unqualifiedKey' on a key's text: @inst:<Class>:<Head>@, the class
-- with its module if any.
unqualified :: Text -> Text
unqualified t = case Text.splitOn ":" <$> Text.stripPrefix "inst:" t of
  Just (cls : rest) ->
    let (m, n) = Text.breakOnEnd "." cls
        key =
          InstanceKey
            { name = n,
              module_ =
                if Text.null m then Nothing else Just (ModuleName (Text.dropEnd 1 m)),
              head = keyHead (Text.intercalate ":" rest)
            }
     in renderDeclId (Inst (unqualifiedKey key))
  _ -> t

-- | Removing the qualifiers from a printed head is the same as
-- printing the tree without them. Without qualifiers, the head stays
-- the same.
propUnqualified :: Property
propUnqualified = property $ do
  ts <- forAll (Gen.list (Range.linear 1 3) genKeyType)
  let key ks = InstanceKey {name = "C", module_ = Nothing, head = keyHead (renderArgs ks)}
      bare = map unqualifyTree ts
  headText (unqualifiedKey (key ts)).head === renderArgs bare
  headText (unqualifiedKey (key bare)).head === renderArgs bare

-- | Scanning a printed head is the same as printing the renamed tree.
propRenamedKeys :: Property
propRenamedKeys = property $ do
  ts <- forAll (Gen.list (Range.linear 1 3) genKeyType)
  names <- forAll genRenames
  let new = map (renameTree names) ts
      hits = nubOrd [n | n <- conNames ts, Map.member n names]
      result = renameKeyNames names (keyHead (renderArgs ts))
  fmap (headText . (.head)) result
    === if null hits then Nothing else Just (renderArgs new)
  fmap (sort . NonEmpty.toList . (.hits)) result
    === if null hits then Nothing else Just (sort hits)

-- | Names for the trees: plain and operators, none of one letter (see
-- Note [Renamed keys]).
plainNames, operatorNames :: [Text]
plainNames = ["Foo", "Bar", "FooBar", "Foo'", "Int#", "Baz", "Foo2", "V3x", "\937mega"]
operatorNames = [":+:", ":*:", "+", "~>", "\8853", ":\8853"]

-- | Some renames: plain names to plain names, operators to operators.
genRenames :: Gen (Map Text Text)
genRenames = do
  plain <- Gen.list (Range.linear 0 3) (pairOf plainNames)
  ops <- Gen.list (Range.linear 0 2) (pairOf operatorNames)
  pure (Map.fromList (plain <> ops))
  where
    pairOf ns = (,) <$> Gen.element ns <*> Gen.element ns

genKeyType :: Gen KeyType
genKeyType =
  Gen.recursive
    Gen.choice
    [ KVar <$> Gen.element ["x", "y", "z"],
      KCon <$> genName,
      genLit,
      pure KWild,
      pure KStar,
      pure KSplice
    ]
    [ Gen.subtermM2 genKeyType genKeyType $ \x y -> do
        f <- Gen.choice [KCon <$> genName, KVar <$> Gen.element ["f", "g"]]
        n <- Gen.int (Range.linear 0 3)
        pure (KApp f (x : replicate n y)),
      Gen.subterm2 genKeyType genKeyType (KFun PlainArrow),
      Gen.subterm3 genKeyType genKeyType genKeyType (\m x y -> KFun (MultArrow m) x y),
      Gen.subterm genKeyType KList,
      Gen.subterm2 genKeyType genKeyType (\x y -> KTuple Boxed [x, y]),
      Gen.subterm3 genKeyType genKeyType genKeyType (\x y z -> KTuple Boxed [x, y, z]),
      Gen.subterm3 genKeyType genKeyType genKeyType (\x y z -> KPromotedList [x, y, z]),
      Gen.subterm2 genKeyType genKeyType (\x y -> KTuple Unboxed [x, y]),
      Gen.subterm2 genKeyType genKeyType (\x y -> KTuple PromotedTuple [x, y]),
      Gen.subterm2 genKeyType genKeyType (\x y -> KSum [x, y]),
      Gen.subterm2 genKeyType genKeyType (\x y -> KPromotedList [x, y]),
      Gen.subterm2 genKeyType genKeyType KKindSig,
      Gen.subterm genKeyType (KForall [KVar "x"] InvisibleForall),
      Gen.subterm2 genKeyType genKeyType (\c x -> KQual [c] x),
      Gen.subterm genKeyType (KIParam "p")
    ]
  where
    genName = do
      n <- Gen.element (plainNames <> operatorNames)
      p <- Gen.bool
      q <- Gen.element [Nothing, Nothing, Just "M", Just "Data.Foo", Just "Foo"]
      pure KName {qualifier = ModuleName <$> q, occ = n, promoted = p}
    genLit =
      Gen.choice
        [ (\n -> let t = Text.pack (show n) in KLit t t) <$> Gen.int (Range.linear 0 99),
          (\s -> let t = Text.pack (show (s :: String)) in KLit t t)
            <$> Gen.element ["Foo", "a \"Foo\" b", "\955\\", "Foo'"],
          (\c -> let t = Text.pack (show c) in KLit t t)
            <$> Gen.element ['F', '\'', '"', '\n', '\955', '[']
        ]

-- | Rename the type and class names of a tree.
renameTree :: Map Text Text -> KeyType -> KeyType
renameTree names = go
  where
    go = \case
      KCon n -> KCon n {occ = Map.findWithDefault n.occ n.occ names}
      KApp f as -> KApp (go f) (map go as)
      KFun a x y -> KFun (arrow a) (go x) (go y)
      KList x -> KList (go x)
      KTuple s xs -> KTuple s (map go xs)
      KSum xs -> KSum (map go xs)
      KPromotedList xs -> KPromotedList (map go xs)
      KKindSig x k -> KKindSig (go x) (go k)
      KForall bs v x -> KForall (map go bs) v (go x)
      KQual cs x -> KQual (map go cs) (go x)
      KIParam n x -> KIParam n (go x)
      t -> t
    arrow = \case
      MultArrow m -> MultArrow (go m)
      a -> a

-- | A tree with no qualifiers.
unqualifyTree :: KeyType -> KeyType
unqualifyTree = go
  where
    go = \case
      KCon n -> KCon n {qualifier = Nothing}
      KApp f as -> KApp (go f) (map go as)
      KFun a x y -> KFun (arrow a) (go x) (go y)
      KList x -> KList (go x)
      KTuple s xs -> KTuple s (map go xs)
      KSum xs -> KSum (map go xs)
      KPromotedList xs -> KPromotedList (map go xs)
      KKindSig x k -> KKindSig (go x) (go k)
      KForall bs v x -> KForall (map go bs) v (go x)
      KQual cs x -> KQual (map go cs) (go x)
      KIParam n x -> KIParam n (go x)
      t -> t
    arrow = \case
      MultArrow m -> MultArrow (go m)
      a -> a

-- | The type and class names of some trees.
conNames :: [KeyType] -> [Text]
conNames = concatMap go
  where
    go = \case
      KCon n -> [n.occ]
      KApp f as -> go f <> concatMap go as
      KFun a x y -> arrow a <> go x <> go y
      KList x -> go x
      KTuple _ xs -> concatMap go xs
      KSum xs -> concatMap go xs
      KPromotedList xs -> concatMap go xs
      KKindSig x k -> go x <> go k
      KForall bs _ x -> concatMap go bs <> go x
      KQual cs x -> concatMap go cs <> go x
      KIParam _ x -> go x
      _ -> []
    arrow = \case
      MultArrow m -> go m
      _ -> []

-- | The declarations of a module, with the extensions the tests need,
-- each one shown with 'one'. Text only gives the reason.
declsOf :: (Decl -> [a]) -> (Text -> a) -> Text -> [a]
declsOf one bad src =
  case parseSource defaultParseSettings (extensions <> src <> "\n") of
    Parsed m -> concatMap one m.declarations
    TextOnly t -> [bad (Text.pack (show t))]
  where
    extensions =
      "{-# LANGUAGE TypeFamilies, DataKinds, PolyKinds, TypeOperators, MagicHash #-}\n\
      \{-# LANGUAGE UnboxedTuples, DerivingStrategies, TypeApplications #-}\n\
      \{-# LANGUAGE ExplicitForAll, TemplateHaskell #-}\n"

-- | Each open family and the instances it lists.
familyInstances :: Text -> [(Text, [Text])]
familyInstances = declsOf one (\t -> (t, []))
  where
    one = \case
      TypeD t | OpenFamily b <- t.form -> [(renderDeclId t.info.id, map renderDeclId b.instances)]
      _ -> []

-- | 'keys' in @module M where@ with these lines.
inModule :: Text -> [Text]
inModule t = keys ("module M where\n" <> t)

-- | 'derived' in @module M where@ with these lines.
derivedIn :: Text -> [Text]
derivedIn t = derived ("module M where\n" <> t)

-- | The ids of every instance and family instance in a module.
keys :: Text -> [Text]
keys = declsOf one id
  where
    one = \case
      InstanceD i -> [renderDeclId i.info.id]
      FamInstD f -> [renderDeclId f.info.id]
      _ -> []

-- | The ids in the deriving clauses of a module's types and data
-- instances.
derived :: Text -> [Text]
derived = declsOf one id
  where
    one = \case
      TypeD t -> case t.form of
        DataType b -> clauses b.derivings
        Newtype b -> clauses b.derivings
        _ -> []
      FamInstD f -> case f.form of
        DataInstance b -> clauses b.derivings
        NewtypeInstance b -> clauses b.derivings
        TypeInstance -> []
      _ -> []
    clauses ds = [renderDeclId c.id | d <- ds, c <- d.classes]

-- | Each instance's id and orphan flag.
orphans :: Text -> [(Text, Bool)]
orphans = declsOf one (\t -> (t, False))
  where
    one = \case
      InstanceD i -> [(renderDeclId i.info.id, i.orphan)]
      FamInstD f -> [(renderDeclId f.info.id, f.orphan)]
      _ -> []

-- | The label of every instance and family instance in a module.
labels :: Text -> [Text]
labels = declsOf one id
  where
    one = \case
      InstanceD i -> [i.label]
      FamInstD f -> [f.label]
      _ -> []

-- | The labels of the deriving clauses of a module's types.
derivedLabels :: Text -> [Text]
derivedLabels = declsOf one id
  where
    one = \case
      TypeD t -> case t.form of
        DataType b -> clauses b.derivings
        Newtype b -> clauses b.derivings
        _ -> []
      FamInstD f -> fam f
      InstanceD i -> case i.form of
        ExplicitInstance b -> concatMap fam b.associated
        _ -> []
      _ -> []
    fam f = case f.form of
      DataInstance b -> clauses b.derivings
      NewtypeInstance b -> clauses b.derivings
      TypeInstance -> []
    clauses ds = [c.label | d <- ds, c <- d.classes]
