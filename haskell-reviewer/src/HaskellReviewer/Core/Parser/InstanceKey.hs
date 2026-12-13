{-# LANGUAGE StrictData #-}

-- | Instance keys (D-20, SPEC §4.6): what tells two instances apart, so
-- the two sides of a diff can be paired. Also the orphan rule.
-- The printer and the orphan rule are pure, on 'KeyType'.
module HaskellReviewer.Core.Parser.InstanceKey
  ( -- * Types
    KeyType (..),
    KName (..),
    Arrow (..),
    TupleSort (..),
    ForallVis (..),
    Head (..),

    -- * From GHC
    instanceHead,
    typeArgs,
    binderParams,
    plainName,

    -- * Qualifiers
    Quals,
    ImportAs (..),
    qualifiers,
    requalify,
    requalifyHead,
    requalifyTypes,

    -- * Keys
    instanceKey,
    familyKey,
    unqualifiedKey,
    Derivable,
    derivable,
    derivableInstance,
    derivedKey,
    derivedArity,
    derivedLabel,
    renderArgs,
    headLabel,

    -- * Renamed types
    RenamedHead (..),
    renameKeyNames,
    isSym,
    operatorChar,

    -- * Orphans
    Locals (..),
    isOrphan,
    localMentions,
  )
where

import Data.Char
  ( isAlpha,
    isAlphaNum,
    isAscii,
    isControl,
    isDigit,
    isPunctuation,
    isSymbol,
    isUpper,
  )
import Data.Containers.ListUtils (nubOrd)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Data.FastString (unpackFS)
import GHC.Hs (GhcPs)
import GHC.Hs qualified as Ghc
import GHC.Parser.Annotation (getLocA)
import GHC.Types.Name.Reader (RdrName, isExact, isOrig_maybe, isQual_maybe, isRdrTyVar)
import GHC.Types.SrcLoc (GenLocated (..), SrcSpan, unLoc)
import HaskellReviewer.Core.Names
  ( InstanceKey (..),
    KeyHead,
    headText,
    keyHead,
    keyHeadChunks,
    keyHeadParts,
  )
import HaskellReviewer.Core.Parser.Helpers (moduleName, occText)
import HaskellReviewer.Core.Project (ModuleName (..))

{- Note [Instance keys]

An instance is a declaration, matched across sides by its key (D-20):
the class name and the head, @inst:Show:Maybe a@. The head is printed
from the AST, so layout and comments don't count:

- the forall and the context are dropped: only the class's arguments
  count. Kind applications (@\@k@) are dropped too;
- type variables are renamed a, b, ..., z, a1, ..., in order of first
  appearance, left to right, over all the arguments. So @Maybe a@ and
  @Maybe b@ are the same key;
- a qualified name keeps its module (D-407): the qualifier becomes the
  module of the import with that alias, so @S.ToSchema@ with
  @import Data.OpenApi as S@ is @Data.OpenApi.ToSchema@. A name written
  bare stays bare, and so does one qualified with this module's own
  name. A qualifier no import has (CPP, a typo), or one that several
  imports share, stays as written ('Quals');
- one argument is printed as is; with several, each is in argument
  position (in parens if it's an application, an operator, ...);
- parens are ours, not the source's: @(Maybe a)@ written with extra
  parens is the same key. Nested operator applications always get
  parens, as we don't know fixities;
- an operator applied to two arguments is printed infix, so @(:+:) a b@
  and @a :+: b@ are the same key (@a M.:+: b@ when qualified, and
  @(M.:+:)@ prefix). Built-ins written prefix are
  printed like the usual form: @(->) a b@ is @a -> b@, @(,) a b@ is
  @(a, b)@, @[] a@ is @[a]@. Unsaturated, they are @(->)@, @(,)@, @[]@.

A family instance has the same kind of key: the family and its
arguments, @inst:F:[a]@.

Keys only use the module's own imports, never other modules: so a key
is known at parse time and doesn't change while indexing runs. The
cost: a re-export gives the module named in the import, not the one
that defines the name, and the two spellings @S.ToSchema@ and
@ToSchema@ of one class are two keys. Matching pairs two such
instances, one on each side, when their keys are equal without modules
('unqualifiedKey', Note [Moves and renames] in
"HaskellReviewer.Core.SemanticDiff").

A class in a deriving clause gives an instance too. Its head is the
class's own arguments, then the type applied to its parameters, minus
the last ones the class takes (its arity, 'derivedArity'):
@data T a b deriving (Functor)@ is @inst:Functor:T a@. The key must be
the same as for the standalone @deriving instance Functor (T a)@:
turning one into the other is a strategy change, not a removed and an
added instance (SPEC §4.6). The arity table only lists well-known
classes; for any other class we assume it takes none, so the two keys
differ. That's a known limit, as are parameters hidden in a kind
signature (@data T a :: Type -> Type@: we only see @a@).

The type's part of a derived head only depends on how many parameters
the class drops, so it is printed once per arity and shared. A class
with no arguments uses it as is: a type with n parameters and n
classes stays linear. A class whose arguments have no variables
(@MonadState S@) prints them and adds the shared part, as another
chunk of the key's head ('KeyHead'), so nothing long is copied.
A class whose arguments have variables (@C s@) is printed whole, as
the renaming depends on them: n such classes on n parameters is
quadratic. That's a known limit (such classes are rare): in the page
and in the index's memory, 1500 such classes on a 1500-parameter type
turn 20 KB of source into a 9 MB page (the parse time limit caps it
near 2000 by 2000). T13 looks at it.

The outline shows a label for people ('headLabel'): the keyword, the
class or family, then every argument in argument position, variables
and qualifiers as written (not renamed), literals decoded (@0x10@ is
@16@, non-ASCII kept, control characters escaped).
@instance MonadState s (State s)@, @type instance F [a]@. A class in a
deriving clause shows the type's name: @instance Show T@; a data
instance shows the family and its arguments, cut like the key:
@instance Show (F (Maybe a))@. Same printer as the keys, so the same
limits: operator chains use our grouping.
-}

{- Note [Orphans]

An instance is an orphan when neither its class nor any type
constructor in its head is declared in this module (GHC's rule, but
syntactic). A name counts as declared here when it's unqualified, or
qualified with this module's name (@Main@ with no @module@ line), and:

- a type, class, family or synonym of this module has that name; or
- it's ticked (@'A@) and a data constructor of this module has that
  name. An unticked one is taken as a type: a constructor named like an
  imported type (@data V = Text Text@) doesn't make @Text@ local.

A family instance is an orphan when neither the family nor any type
constructor in its arguments is from this module. An instance from a
deriving clause is never an orphan.
-}

-- * Types

-- | A type, as far as keys care.
data KeyType
  = KVar Text
  | KCon KName
  | -- | Never with an empty list.
    KApp KeyType [KeyType]
  | KFun Arrow KeyType KeyType
  | KList KeyType
  | KTuple TupleSort [KeyType]
  | -- | @(# a | b #)@.
    KSum [KeyType]
  | -- | @'[a, b]@.
    KPromotedList [KeyType]
  | -- | As in a key, and as written (for labels).
    KLit Text Text
  | KWild
  | KStar
  | KKindSig KeyType KeyType
  | -- | Binders and the body.
    KForall [KeyType] ForallVis KeyType
  | KQual [KeyType] KeyType
  | KIParam Text KeyType
  | KSplice
  deriving (Eq, Show)

-- | A type constructor or data constructor name.
data KName = KName
  { qualifier :: Maybe ModuleName,
    occ :: Text,
    -- | Written with a tick.
    promoted :: Bool
  }
  deriving (Eq, Show)

-- | A function arrow.
data Arrow = PlainArrow | LinearArrow | MultArrow KeyType
  deriving (Eq, Show)

-- | Which kind of tuple.
data TupleSort = Boxed | Unboxed | PromotedTuple
  deriving (Eq, Show)

-- | @forall a ->@ or @forall a.@.
data ForallVis = VisibleForall | InvisibleForall
  deriving (Eq, Show)

-- | An instance head: the class and its arguments.
data Head = Head
  { className :: KName,
    -- | Where the class name is, if it's a name.
    classSpan :: Maybe SrcSpan,
    args :: [KeyType]
  }
  deriving (Show)

-- | The direct parts of a type, in print order (but see 'Arrow').
children :: KeyType -> [KeyType]
children = \case
  KApp f as -> f : as
  -- Renaming order puts the multiplicity first, though it prints
  -- between the sides. Fine: keys only need to agree with themselves.
  KFun (MultArrow m) x y -> [m, x, y]
  KFun _ x y -> [x, y]
  KList x -> [x]
  KTuple _ xs -> xs
  KSum xs -> xs
  KPromotedList xs -> xs
  KKindSig x k -> [x, k]
  KForall bs _ x -> bs <> [x]
  KQual cs x -> cs <> [x]
  KIParam _ x -> [x]
  KVar _ -> []
  KCon _ -> []
  KLit _ _ -> []
  KWild -> []
  KStar -> []
  KSplice -> []

-- * From GHC

-- | The head of @instance ctx => C t1 t2@ or @deriving instance ...@,
-- or of a class in a deriving clause.
instanceHead :: Ghc.LHsSigType GhcPs -> Head
instanceHead (L _ sig) = case sig of
  Ghc.HsSig {Ghc.sig_body = body} -> go (strip body)
  where
    strip (L l t) = case t of
      Ghc.HsForAllTy {Ghc.hst_body = b} -> strip b
      Ghc.HsQualTy {Ghc.hst_body = b} -> strip b
      Ghc.HsParTy _ b -> strip b
      Ghc.HsDocTy _ b _ -> strip b
      _ -> L l t
    go lt = case spine lt [] of
      (L _ (Ghc.HsTyVar _ prom n), as) ->
        Head
          { className = kname prom (unLoc n),
            classSpan = Just (getLocA n),
            args = map keyType as
          }
      (L _ (Ghc.HsOpTy _ prom a n b), []) ->
        Head
          { className = kname prom (unLoc n),
            classSpan = Just (getLocA n),
            args = [keyType a, keyType b]
          }
      (h, as) ->
        -- Not a class name (a splice, say): print it as the class.
        Head
          { className = KName Nothing (renderArgs [keyType h]) False,
            classSpan = Nothing,
            args = map keyType as
          }

-- | Peel applications, kind applications and parens off the left.
-- Linear: arguments are consed onto the accumulator.
spine ::
  Ghc.LHsType GhcPs -> [Ghc.LHsType GhcPs] -> (Ghc.LHsType GhcPs, [Ghc.LHsType GhcPs])
spine lt@(L _ t) acc = case t of
  Ghc.HsAppTy _ f x -> spine f (x : acc)
  Ghc.HsAppKindTy _ f _ -> spine f acc
  Ghc.HsParTy _ x -> spine x acc
  Ghc.HsDocTy _ x _ -> spine x acc
  _ -> (lt, acc)

-- | A GHC type as a 'KeyType'.
keyType :: Ghc.LHsType GhcPs -> KeyType
keyType lt = case spine lt [] of
  (L _ (Ghc.HsTyVar _ Ghc.NotPromoted (L _ n)), as)
    | Just b <- builtin n -> builtinApp b (map keyType as)
  (h, []) -> atom h
  (h, as) -> case atom h of
    -- An application of an application: @(f a) b@ after parens.
    KApp f bs -> KApp f (bs <> map keyType as)
    k -> KApp k (map keyType as)
  where
    atom (L _ t) = case t of
      Ghc.HsTyVar _ prom (L _ n)
        | isRdrTyVar n -> KVar (occText n)
        | otherwise -> KCon (kname prom n)
      Ghc.HsOpTy _ prom a (L _ n) b
        | isRdrTyVar n -> KApp (KVar (occText n)) [keyType a, keyType b]
        | otherwise -> KApp (KCon (kname prom n)) [keyType a, keyType b]
      Ghc.HsForAllTy {Ghc.hst_tele = tele, Ghc.hst_body = b} -> case tele of
        Ghc.HsForAllVis {Ghc.hsf_vis_bndrs = bs} ->
          KForall (map binder bs) VisibleForall (keyType b)
        Ghc.HsForAllInvis {Ghc.hsf_invis_bndrs = bs} ->
          KForall (map binder bs) InvisibleForall (keyType b)
      Ghc.HsQualTy {Ghc.hst_ctxt = L _ ctx, Ghc.hst_body = b} ->
        KQual (map keyType ctx) (keyType b)
      Ghc.HsFunTy _ mult a b -> KFun (arrow mult) (keyType a) (keyType b)
      Ghc.HsListTy _ a -> KList (keyType a)
      Ghc.HsTupleTy _ Ghc.HsUnboxedTuple as -> KTuple Unboxed (map keyType as)
      Ghc.HsTupleTy _ Ghc.HsBoxedOrConstraintTuple as -> KTuple Boxed (map keyType as)
      Ghc.HsSumTy _ as -> KSum (map keyType as)
      Ghc.HsIParamTy _ (L _ (Ghc.HsIPName n)) a ->
        KIParam (Text.pack (unpackFS n)) (keyType a)
      Ghc.HsStarTy _ _ -> KStar
      Ghc.HsKindSig _ a k -> KKindSig (keyType a) (keyType k)
      Ghc.HsSpliceTy _ _ -> KSplice
      Ghc.HsExplicitListTy _ _ as -> KPromotedList (map keyType as)
      Ghc.HsExplicitTupleTy _ _ as -> KTuple PromotedTuple (map keyType as)
      Ghc.HsTyLit _ l -> case l of
        Ghc.HsNumTy _ n -> let d = Text.pack (show n) in KLit d d
        Ghc.HsStrTy _ s ->
          KLit (Text.pack (show (unpackFS s))) (written '"' (Text.pack (unpackFS s)))
        Ghc.HsCharTy _ c -> KLit (Text.pack (show c)) (written '\'' (Text.singleton c))
      Ghc.HsWildCardTy _ -> KWild
      -- Taken off by 'spine'; here for completeness.
      Ghc.HsAppTy _ f x -> KApp (keyType f) [keyType x]
      Ghc.HsAppKindTy _ f _ -> keyType f
      Ghc.HsParTy _ x -> keyType x
      Ghc.HsDocTy _ x _ -> keyType x
      Ghc.XHsType _ -> KWild
    arrow = \case
      Ghc.HsLinearAnn _ -> LinearArrow
      Ghc.HsExplicitMult _ m -> MultArrow (keyType m)
      _ -> PlainArrow
    binder (L _ b) = case b of
      Ghc.HsTvb {Ghc.tvb_var = v, Ghc.tvb_kind = k} -> case k of
        Ghc.HsBndrKind _ kind -> KKindSig (bndrVar v) (keyType kind)
        _ -> bndrVar v

-- | A string or char literal for a label: quoted; the quote, the
-- backslash and control characters escaped, non-ASCII kept.
written :: Char -> Text -> Text
written q t = Text.singleton q <> Text.concatMap esc t <> Text.singleton q
  where
    esc c
      | c == q || c == '\\' = Text.pack ['\\', c]
      | isControl c = Text.dropEnd 1 (Text.drop 1 (Text.pack (show c)))
      | otherwise = Text.singleton c

-- | A built-in type constructor written prefix.
data Builtin = FunCon | ListCon | TupleCon TupleSort Int

-- | @(->)@, @[]@, @(,)@, @(# , #)@. The parser gives them Exact or Orig
-- names, which user code can't write, so a user's own @List@ isn't one.
builtin :: RdrName -> Maybe Builtin
builtin n
  | isExact n || isOrig n = case occText n of
      "->" -> Just FunCon
      "List" -> Just ListCon
      o -> tuple o
  | otherwise = Nothing
  where
    isOrig = isJust . isOrig_maybe
    tuple o = do
      rest <- Text.stripPrefix "Tuple" o
      let (digits, hash) = Text.span isDigit rest
      k <- if Text.null digits then Nothing else Just (read (Text.unpack digits))
      case hash of
        "" -> Just (TupleCon Boxed k)
        "#" -> Just (TupleCon Unboxed k)
        _ -> Nothing

-- | A built-in applied to arguments: the usual form when saturated.
builtinApp :: Builtin -> [KeyType] -> KeyType
builtinApp b as = case (b, as) of
  (FunCon, [x, y]) -> KFun PlainArrow x y
  (ListCon, [x]) -> KList x
  (TupleCon s k, _) | length as == k -> KTuple s as
  _ -> case as of
    [] -> con
    _ -> KApp con as
  where
    con = KCon KName {qualifier = Nothing, occ = prefixText, promoted = False}
    prefixText = case b of
      FunCon -> "->"
      ListCon -> "[]"
      TupleCon Unboxed k -> "(#" <> Text.replicate (k - 1) "," <> "#)"
      TupleCon _ k -> "(" <> Text.replicate (k - 1) "," <> ")"

-- | A binder's variable.
bndrVar :: Ghc.HsBndrVar GhcPs -> KeyType
bndrVar = \case
  Ghc.HsBndrVar _ (L _ n) -> KVar (occText n)
  _ -> KWild

-- | The visible arguments of a family instance: kind arguments
-- (@\@k@) dropped.
typeArgs :: [Ghc.LHsTypeArg GhcPs] -> [KeyType]
typeArgs = mapMaybe $ \case
  Ghc.HsValArg _ t -> Just (keyType t)
  _ -> Nothing

-- | A data declaration's visible parameters, as variables (kinds
-- dropped).
binderParams :: [Ghc.LHsTyVarBndr (Ghc.HsBndrVis GhcPs) GhcPs] -> [KeyType]
binderParams bs =
  [ bndrVar v
  | L _ Ghc.HsTvb {Ghc.tvb_flag = Ghc.HsBndrRequired _, Ghc.tvb_var = v} <- bs
  ]

-- | A name as written, no tick.
plainName :: RdrName -> KName
plainName = kname Ghc.NotPromoted

kname :: Ghc.PromotionFlag -> RdrName -> KName
kname prom n =
  KName
    { qualifier = moduleName . fst <$> isQual_maybe n,
      occ = occText n,
      promoted = case prom of
        Ghc.IsPromoted -> True
        Ghc.NotPromoted -> False
    }

-- * Qualifiers

-- | What each qualifier in a module stands for. See Note [Instance
-- keys].
newtype Quals = Quals (Map ModuleName Target)

-- | Where a qualifier points.
data Target
  = -- | This module: the name is bare.
    Bare
  | -- | Another module.
    ToModule ModuleName
  | -- | Several modules: kept as written.
    Shared
  deriving (Eq)

-- | One import, as far as qualifiers care.
data ImportAs = ImportAs
  { -- | The @as@ name, or the module's name.
    alias :: ModuleName,
    module_ :: ModuleName
  }

-- | The qualifiers of a module with this name and these imports.
qualifiers :: ModuleName -> [ImportAs] -> Quals
qualifiers self imports =
  Quals
    (Map.fromListWith both ((self, Bare) : [(i.alias, ToModule i.module_) | i <- imports]))
  where
    both a b = if a == b then a else Shared

-- | A name with its qualifier mapped.
requalify :: Quals -> KName -> KName
requalify (Quals qs) n = case n.qualifier of
  Nothing -> n
  Just q -> case Map.lookup q qs of
    Just Bare -> n {qualifier = Nothing}
    Just (ToModule m) -> n {qualifier = Just m}
    Just Shared -> n
    -- Unknown: as written.
    Nothing -> n

-- | 'requalify' every name. The same list when none is qualified.
requalifyTypes :: Quals -> [KeyType] -> [KeyType]
requalifyTypes qs ts
  | all (isNothing . (.qualifier)) (headNames ts) = ts
  | otherwise = map (mapNames (requalify qs)) ts

-- | 'requalify' the class and the arguments.
requalifyHead :: Quals -> Head -> Head
requalifyHead qs h =
  h {className = requalify qs h.className, args = requalifyTypes qs h.args}

-- | Change every name in a type.
mapNames :: (KName -> KName) -> KeyType -> KeyType
mapNames f = go
  where
    go = \case
      KCon n -> KCon (f n)
      KApp g as -> KApp (go g) (map go as)
      KFun a x y -> KFun (arrow a) (go x) (go y)
      KList x -> KList (go x)
      KTuple s xs -> KTuple s (map go xs)
      KSum xs -> KSum (map go xs)
      KPromotedList xs -> KPromotedList (map go xs)
      KKindSig x k -> KKindSig (go x) (go k)
      KForall bs v x -> KForall (map go bs) v (go x)
      KQual cs x -> KQual (map go cs) (go x)
      KIParam n x -> KIParam n (go x)
      t@(KVar _) -> t
      t@(KLit _ _) -> t
      KWild -> KWild
      KStar -> KStar
      KSplice -> KSplice
    arrow = \case
      MultArrow m -> MultArrow (go m)
      a -> a

-- * Keys

-- | The key of an instance with this head, already 'requalifyHead'ed.
-- See Note [Instance keys].
instanceKey :: Head -> InstanceKey
instanceKey h =
  InstanceKey
    { name = h.className.occ,
      module_ = h.className.qualifier,
      head = keyHead (renderArgs h.args)
    }

-- | A family instance's key: the family and its arguments, already
-- requalified.
familyKey :: KName -> [KeyType] -> InstanceKey
familyKey fam args =
  InstanceKey {name = fam.occ, module_ = fam.qualifier, head = keyHead (renderArgs args)}

-- | The key without modules. Matching pairs leftovers by it (Note
-- [Instance keys]).
unqualifiedKey :: InstanceKey -> InstanceKey
unqualifiedKey k = k {module_ = Nothing, head = h}
  where
    h
      | any (Text.any (== '.')) (keyHeadParts k.head) =
          let (out, _) = scanHead (const Nothing) DropQualifiers (headText k.head)
           in keyHead (Text.concat out)
      | otherwise = k.head

-- | A type (or data instance) with its parameters, ready for the keys
-- of its deriving clauses. Build it once per type: the heads of classes
-- without arguments are shared (Note [Instance keys]).
data Derivable = Derivable
  { -- | The type or family, requalified, for keys.
    name :: KName,
    -- | Its parameters, requalified, for keys.
    params :: [KeyType],
    -- | The type or family as written, for labels.
    labelName :: KName,
    -- | The parameters as written, for labels.
    labelParams :: [KeyType],
    count :: Int,
    -- | The head for a class without arguments, by how many parameters
    -- it drops (0 to 2). Lazy: each is printed when first used.
    plainHeads :: [Text],
    -- | The same, in argument position, for a class whose arguments
    -- have no variables.
    argHeads :: [Text],
    -- | Labels show the parameters too (a data instance), not just the
    -- name.
    showsParams :: Bool
  }

-- | See 'Derivable'. The name and the parameters as written.
derivable :: Quals -> KName -> [KeyType] -> Derivable
derivable qs n0 ps0 =
  Derivable
    { name = n,
      params = ps,
      labelName = n0,
      labelParams = ps0,
      count = c,
      plainHeads = [renderArgs [t] | t <- kept],
      argHeads = [piece (renaming [t]) AppArg t | t <- kept],
      showsParams = False
    }
  where
    n = requalify qs n0
    ps = requalifyTypes qs ps0
    c = length ps
    kept = [applied n (take (c - d) ps) | d <- [0 .. 2]]

-- | Like 'derivable', for a data instance: the arguments are the
-- parameters, and labels show them.
derivableInstance :: Quals -> KName -> [KeyType] -> Derivable
derivableInstance qs n args = (derivable qs n args) {showsParams = True}

-- | The type applied to these parameters.
applied :: KName -> [KeyType] -> KeyType
applied n ps = if null ps then con else KApp con ps
  where
    con = KCon n {promoted = False}

-- | The key of a class in a deriving clause (its head, already
-- 'requalifyHead'ed). See Note [Instance keys].
derivedKey :: Derivable -> Head -> InstanceKey
derivedKey ty cls =
  InstanceKey {name = cls.className.occ, module_ = cls.className.qualifier, head = h}
  where
    d = min (derivedArity cls.className.occ) ty.count
    kept = take (ty.count - d) ty.params
    own = renderArgs (cls.args <> [applied ty.name kept])
    -- No variables in the class's arguments: the type's part is
    -- renamed alone, so it can be shared.
    closed = Text.intercalate " " (map (piece Map.empty AppArg) cls.args)
    h = case (cls.args, drop d ty.plainHeads, drop d ty.argHeads) of
      ([], shared : _, _) -> keyHeadChunks [shared]
      (_, _, shared : _) | null (varsOf cls.args) -> keyHeadChunks [closed, " ", shared]
      _ -> keyHead own

-- | The label of a class in a deriving clause (its head as written):
-- @instance Show T@. The type's name only (so n classes on n
-- parameters stay linear), but a data instance shows the family and
-- its arguments.
derivedLabel :: Derivable -> Head -> Text
derivedLabel ty cls = headLabel "instance" cls.className (cls.args <> [shown])
  where
    -- Same cut as the key.
    d = min (derivedArity cls.className.occ) ty.count
    shown =
      applied
        ty.labelName
        (if ty.showsParams then take (ty.count - d) ty.labelParams else [])

-- | How many of the type's last parameters a derivable class takes.
-- Only well-known classes; others take none. See Note [Instance keys].
derivedArity :: Text -> Int
derivedArity c
  | Set.member c ones = 1
  | Set.member c twos = 2
  | otherwise = 0
  where
    ones =
      Set.fromList
        [ "Functor",
          "Foldable",
          "Traversable",
          "Generic1",
          "Applicative",
          "Alternative",
          "Contravariant",
          "Monad",
          "MonadFail",
          "MonadIO",
          "MonadPlus",
          "MonadFix",
          "MonadZip",
          "MonadState",
          "MonadReader",
          "MonadWriter",
          "MonadError",
          "MonadRWS",
          "MonadCont",
          "MonadThrow",
          "MonadCatch",
          "MonadMask",
          "MonadUnliftIO",
          "MonadBase",
          "MonadBaseControl",
          "PrimMonad",
          "MonadLogger",
          "MonadResource",
          "Eq1",
          "Ord1",
          "Show1",
          "Read1",
          "NFData1",
          "Hashable1"
        ]
    twos =
      Set.fromList
        [ "Bifunctor",
          "Bifoldable",
          "Bitraversable",
          "Category",
          "Profunctor",
          "Arrow",
          "ArrowChoice",
          "Eq2",
          "Ord2",
          "Show2",
          "Read2"
        ]

-- | Print a head's arguments, variables renamed. See Note [Instance
-- keys].
renderArgs :: [KeyType] -> Text
renderArgs ts = Text.intercalate " " $ case ts of
  [t] -> [piece names Top t]
  _ -> map (piece names AppArg) ts
  where
    names = renaming ts

-- | A head for people: the keyword, the class (or family) and every
-- argument in argument position, variables and qualifiers as written.
-- See Note [Instance keys].
headLabel :: Text -> KName -> [KeyType] -> Text
headLabel keyword n as = Text.unwords (keyword : name : map label as)
  where
    -- A splice standing for the class has no parens.
    name
      | "$(" `Text.isPrefixOf` n.occ = n.occ
      | otherwise = label (KCon n {promoted = False})
    label t = Text.concat (render ForLabel Map.empty AppArg t [])

-- | One type, printed with these names.
piece :: Map Text Text -> Prec -> KeyType -> Text
piece names p t = Text.concat (render ForKey names p t [])

-- | The variables, in print order, repeats kept.
varsOf :: [KeyType] -> [Text]
varsOf = foldr vars []
  where
    vars t rest = case t of
      KVar v -> v : rest
      _ -> foldr vars rest (children t)

-- | Pieces of text, joined once at the end, so deep types print in
-- linear time.
type Pieces = [Text] -> [Text]

-- | Variables to their new names, in order of first appearance.
renaming :: [KeyType] -> Map Text Text
renaming ts = fst (foldl add (Map.empty, 0 :: Int) (varsOf ts))
  where
    add (m, n) v
      | Map.member v m = (m, n)
      | otherwise = (Map.insert v (fresh n) m, n + 1)
    fresh n =
      let (q, r) = n `divMod` 26
          letter = Text.singleton (toEnum (fromEnum 'a' + r))
       in if q == 0 then letter else letter <> Text.pack (show q)

-- | Where a type is printed, from loosest to tightest.
data Prec
  = Top
  | -- | Left of an arrow or @::@.
    FunLeft
  | -- | An operand of an operator.
    OpArg
  | -- | An argument of an application.
    AppArg
  deriving (Eq, Ord)

-- | What a printed type is for.
data Out = ForKey | ForLabel
  deriving (Eq)

-- | Print at a precedence. For labels, literals are decoded text and
-- there is no double space in @(# #)@.
render :: Out -> Map Text Text -> Prec -> KeyType -> Pieces
render out names = go
  where
    go :: Prec -> KeyType -> Pieces
    go p = \case
      KVar v -> txt (Map.findWithDefault v v names)
      KCon n -> prefixName n
      KApp (KCon n) [a, b]
        | isSym n.occ -> parens (p >= OpArg) (infixApp (tick n <> qual n <> n.occ) a b)
      KApp f as -> parens (p >= AppArg) (go AppArg f . foldr (\a r -> spaced a . r) id as)
      KFun a x y -> parens (p >= FunLeft) (go FunLeft x . arrow a . go Top y)
      KList x -> txt "[" . go Top x . txt "]"
      KTuple Boxed xs -> txt "(" . commas xs . txt ")"
      KTuple Unboxed [] | out == ForLabel -> txt "(# #)"
      KTuple Unboxed xs -> txt "(# " . commas xs . txt " #)"
      KTuple PromotedTuple xs -> txt "'(" . commas xs . txt ")"
      KSum xs -> txt "(# " . sepBy " | " xs . txt " #)"
      KPromotedList xs -> txt "'[" . commas xs . txt "]"
      KLit k w -> txt (if out == ForLabel then w else k)
      KWild -> txt "_"
      KStar -> txt "*"
      KKindSig x k -> parens (p >= FunLeft) (go FunLeft x . txt " :: " . go Top k)
      KForall bs vis x ->
        parens (p >= FunLeft) $
          txt "forall"
            . foldr (\b r -> txt " " . go AppArg b . r) id bs
            . txt (if vis == VisibleForall then " -> " else ". ")
            . go Top x
      KQual cs x -> parens (p >= FunLeft) (context cs . txt " => " . go Top x)
      KIParam n x -> parens (p >= FunLeft) (txt ("?" <> n <> " :: ") . go Top x)
      KSplice -> txt "$(..)"
    spaced a = txt " " . go AppArg a
    infixApp op a b = go OpArg a . txt (" " <> op <> " ") . go OpArg b
    arrow = \case
      PlainArrow -> txt " -> "
      LinearArrow -> txt " %1 -> "
      MultArrow m -> txt " %" . go AppArg m . txt " -> "
    context = \case
      [c] -> go FunLeft c
      cs -> txt "(" . commas cs . txt ")"
    commas = sepBy ", "
    sepBy s xs = case xs of
      [] -> id
      x : rest -> go Top x . foldr (\y r -> txt s . go Top y . r) id rest
    parens b q = if b then txt "(" . q . txt ")" else q
    txt t = (t :)
    prefixName n
      | isSym n.occ = txt (tick n <> "(" <> qual n <> n.occ <> ")")
      | otherwise = txt (tick n <> qual n <> n.occ)
    tick n = if n.promoted then "'" else ""
    qual n = case n.qualifier of
      Just (ModuleName m) -> m <> "."
      Nothing -> ""

-- | An operator name, like @:+:@ or @~@ (not @(,)@ or @[]@).
isSym :: Text -> Bool
isSym t = case Text.uncons t of
  Just (c, _) -> not (isAlpha c || c `elem` ("_([\"'" :: String))
  Nothing -> False

-- * Renamed types

{- Note [Renamed keys]

When a type is renamed (Note [Moves and renames] in
"HaskellReviewer.Core.SemanticDiff"), its instances get new keys. To
find them, the old key goes through the renames: 'renameKeyNames'.
Keys are printed text (D-146), with no tree kept, so it scans the
text, once, left to right:

- a name (letters, digits, @_@, @'@, then any @#@) or an operator (a
  run of symbols) is looked up, and replaced if found. Ticked names
  too: the tick is copied, the name after it is looked up;
- a qualifier (an upper-case name followed straight by @.@ and a name
  or an operator: @Data.Map.Map@, @M.:+:@) is copied, not looked up.
  The name after it is looked up by its spelling, as any other. So a
  module named like a renamed type is left alone;
- string and char literals are copied as they are (D-382);
- everything else is copied.

Each name is looked up in the old names only, so the scanner handles a
swap (@Foo@ to @Bar@ and @Bar@ to @Foo@). The diff never pairs one,
though: both names are on both sides, so matching by id wins.
Variables are printed as @a@, @b@..., so they never hit a type name.

The result is the head the renamed tree would print, since the printer
puts spaces or brackets around every name and operator. A test checks
it. Known limits, both harmless (a name is missed, the text stays the
same):

- @'F'@ is read as a char literal, never as the ticked name @F'@;
- @'(')'@ is read as the char @(@, never as a promoted tuple starting
  with the char @)@.

A @'(@ or @'[@ followed by a quote is a char literal only when a space,
comma, bracket or the end comes after it.
-}

-- | A head after 'renameKeyNames'.
data RenamedHead = RenamedHead
  { head :: KeyHead,
    -- | The old names it had, in order, each once.
    hits :: NonEmpty Text
  }

-- | The head with the names replaced (old name to new name). Nothing
-- when no name is in the map. See Note [Renamed keys].
renameKeyNames :: Map Text Text -> KeyHead -> Maybe RenamedHead
renameKeyNames names h
  | Map.null names = Nothing
  | otherwise = case nubOrd hits of
      [] -> Nothing
      x : xs -> Just RenamedHead {head = keyHead (Text.concat out), hits = x :| xs}
  where
    (out, hits) = scanHead (`Map.lookup` names) KeepQualifiers (headText h)

-- | What 'scanHead' does with qualifiers.
data QualMode = KeepQualifiers | DropQualifiers

-- | Scan a head's text once (Note [Renamed keys]): each name or
-- operator goes through the lookup. The pieces of the new text, and
-- the names found.
scanHead :: (Text -> Maybe Text) -> QualMode -> Text -> ([Text], [Text])
scanHead look mode = scan
  where
    scan t = case Text.uncons t of
      Nothing -> ([], [])
      Just (c, rest)
        | c == '"' -> keep (quoted '"' t)
        | c == '\'' -> keep (charOrTick t rest)
        | isDigit c -> keep (Text.span isAlphaNum t)
        | Just (q, r) <- qualifierSpan t -> case mode of
            KeepQualifiers -> keep (q, r)
            DropQualifiers -> scan r
        | c == '_' || isAlpha c -> name (nameSpan t)
        | operatorChar c -> name (Text.span operatorChar t)
        | otherwise -> keep (Text.splitAt 1 t)
    keep (a, b) = let (xs, hs) = scan b in (a : xs, hs)
    name (a, b) = case look a of
      Just n -> let (xs, hs) = scan b in (n : xs, a : hs)
      Nothing -> keep (a, b)
    nameSpan t =
      let (a, b) = Text.span (\c -> isAlphaNum c || c == '_' || c == '\'') t
          (hashes, b') = Text.span (== '#') b
       in (a <> hashes, b')
    -- A char literal or a tick: see Note [Renamed keys].
    charOrTick t rest = case Text.unpack (Text.take 2 rest) of
      '\\' : _ -> quoted '\'' t
      [c, '\'']
        | c `notElem` ['(', '['] || closes (Text.drop 3 t) -> Text.splitAt 3 t
      _ -> Text.splitAt 1 t
    closes r = maybe True (\(c, _) -> c `elem` [' ', ',', ')', ']']) (Text.uncons r)

-- | A qualifier at the start of a text (@M.@ in @M.T@), and the rest:
-- an upper-case name, then @.@, then a name or an operator.
qualifierSpan :: Text -> Maybe (Text, Text)
qualifierSpan t = do
  (c, _) <- Text.uncons t
  let (a, b) = Text.span (\x -> isAlphaNum x || x == '_' || x == '\'') t
  ('.', b') <- Text.uncons b
  (d, _) <- Text.uncons b'
  if isUpper c && (d == '_' || isAlpha d || operatorChar d)
    then Just (Text.splitAt (Text.length a + 1) t)
    else Nothing

-- | A quoted literal at the start of a text, and the rest. A backslash
-- escapes the next character.
quoted :: Char -> Text -> (Text, Text)
quoted q t = Text.splitAt (1 + inside 0 (Text.drop 1 t)) t
  where
    inside :: Int -> Text -> Int
    inside n s = case Text.uncons s of
      Nothing -> n
      Just (c, r)
        | c == q -> n + 1
        | c == '\\' -> inside (n + 2) (Text.drop 1 r)
        | otherwise -> inside (n + 1) r

-- | Part of an operator, as GHC's lexer says: ASCII symbols, and
-- Unicode symbols and punctuation.
operatorChar :: Char -> Bool
operatorChar c
  | isAscii c = c `elem` ("!#$%&*+./<=>?@\\^|-~:" :: String)
  | otherwise = isSymbol c || isPunctuation c

-- * Orphans

-- | The names this module declares, for 'isOrphan'.
data Locals = Locals
  { -- | @Main@ when there's no @module@ line.
    self :: ModuleName,
    -- | Types, classes, families, synonyms.
    types :: Set Text,
    -- | Data constructors, for ticked names.
    constructors :: Set Text
  }

-- | See Note [Orphans]. The class (or family) and the head's arguments.
isOrphan :: Locals -> KName -> [KeyType] -> Bool
isOrphan locals cls args = not (any (isLocal locals) (cls : headNames args))

-- | The types and classes of this module an instance head names: the
-- class first, then in source order, each once. Ticked constructors
-- don't count. The page puts the instance under each of them.
localMentions :: Locals -> KName -> [KeyType] -> [Text]
localMentions locals cls args =
  nubOrd [n.occ | n <- cls : headNames args, not n.promoted, isLocal locals n]

-- | Declared in this module. See Note [Orphans].
isLocal :: Locals -> KName -> Bool
isLocal locals n =
  Set.member n.occ (if n.promoted then locals.constructors else locals.types)
    && maybe True (== locals.self) n.qualifier

-- | The names in a head's arguments, in source order.
headNames :: [KeyType] -> [KName]
headNames = foldr cons []
  where
    cons t rest = case t of
      KCon n -> n : rest
      _ -> foldr cons rest (children t)
