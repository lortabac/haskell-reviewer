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
    TypeDecl (..),
    TypeForm (..),
  )
import HaskellReviewer.Core.ModuleModel (ModuleParse (..), ParsedModule (..))
import HaskellReviewer.Core.Names (headText, keyHead, renderDeclId)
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
      testCase "qualifiers dropped, kind applications dropped" $ do
        keys "instance M.C (M.T a)" @?= ["inst:C:T a"]
        keys "instance C (Proxy @k a)" @?= ["inst:C:Proxy a"]
        keys "instance C (Proxy (a :: k))" @?= ["inst:C:Proxy (a :: b)"],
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
                ("inst:Show:T", True),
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
                "inst:C:(X Int) [Y] (T a b)",
                "inst:Functor:T a"
              ],
      testCase "labels: variables as written, every argument in argument position" $ do
        labels "instance MonadState s (State s)" @?= ["instance MonadState s (State s)"]
        labels "instance forall s. Show s => C (Maybe s)" @?= ["instance C (Maybe s)"]
        labels "instance C [x] (a, b) Int" @?= ["instance C [x] (a, b) Int"]
        labels "instance (:+:) a b" @?= ["instance (:+:) a b"]
        labels "instance a :+: b" @?= ["instance (:+:) a b"]
        labels "instance C" @?= ["instance C"]
        labels "deriving instance M.C (M.T a)" @?= ["instance C (T a)"]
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
          @?= [("inst:Show:T", False), ("inst:Show:T", True)],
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
      testCase "renamed keys: a swap" $
        renamed [("Foo", "Bar"), ("Bar", "Foo")] "Either Foo Bar"
          @?= Just ("Either Bar Foo", ["Foo", "Bar"]),
      testProperty "renamed keys: as if the tree was renamed" propRenamedKeys
    ]

-- | 'renameKeyNames' on a head's text: the new text and the old names.
renamed :: [(Text, Text)] -> Text -> Maybe (Text, [Text])
renamed names t = case renameKeyNames (Map.fromList names) (keyHead t) of
  Just r -> Just (headText r.head, NonEmpty.toList r.hits)
  Nothing -> Nothing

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
      pure KName {qualifier = Nothing, occ = n, promoted = p}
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
