{-# LANGUAGE StrictData #-}

-- | The units of the semantic diff (SPEC §4.6) and how two matched
-- units compare. See Note [Semantic diff] in
-- "HaskellReviewer.Core.SemanticDiff".
module HaskellReviewer.Core.SemanticDiff.Units
  ( -- * Units
    UnitKind (..),
    kindRank,
    Unit (..),
    FormKey (..),
    FamFlavour (..),
    StrategyKey (..),
    SideSource (..),
    moduleUnits,

    -- * Comparing
    Change (..),
    DocsAlso (..),
    NameMode (..),
    Placeholders,
    ownNames,
    followedNames,
    compareUnits,

    -- * Renames
    similarityTokens,
    replaceOwnName,
  )
where

import Data.Char (isAlpha, isAlphaNum, isUpper)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import HaskellReviewer.Core.Cpp.Facts (FactsUsed)
import HaskellReviewer.Core.DeclSimilarity (SimToken (..))
import HaskellReviewer.Core.Decls
  ( ClassDecl (..),
    Decl (..),
    DeclInfo (..),
    DerivStrategy (..),
    Derived (..),
    Extent (..),
    FamInstDecl (..),
    FamInstForm (..),
    InstanceDecl (..),
    InstanceForm (..),
    MethodDecl (..),
    Part (..),
    PartRole (..),
    PatSynDecl (..),
    TypeDecl (..),
    ValueDecl (..),
    WarningText (..),
    mkExtent,
  )
import HaskellReviewer.Core.ModuleModel (ParsedModule (..))
import HaskellReviewer.Core.Names (DeclId, declName)
import HaskellReviewer.Core.Parser (ParseSettings, sameParse)
import HaskellReviewer.Core.Parser.InstanceKey (isSym, operatorChar)
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Core.SourceText (SourceLines, sliceSpan)
import HaskellReviewer.Core.Span (Col, Line, Span (..))
import HaskellReviewer.Core.Tokens (Token (..), TokenClass (..), Tokens, tokensIn)

-- * Units

-- | What a unit is. An instance also says how it is written. A family
-- instance says if it is a type or a data instance.
data UnitKind
  = TypeUnit
  | ClassUnit
  | MethodUnit
  | FamInstUnit FamFlavour
  | InstanceUnit FormKey
  | PatSynUnit
  | ValueUnit
  deriving (Eq, Show)

-- | The order of entries inside a group of the view: types first.
kindRank :: UnitKind -> Int
kindRank = \case
  TypeUnit -> 0
  ClassUnit -> 1
  MethodUnit -> 2
  FamInstUnit _ -> 3
  InstanceUnit _ -> 4
  PatSynUnit -> 5
  ValueUnit -> 6

-- | One thing the view can list: a top-level declaration, a class
-- method, an instance or a top-level family instance.
data Unit = Unit
  { id :: DeclId,
    kind :: UnitKind,
    -- | A class's extent has its methods cut out.
    extent :: Extent,
    -- | Where its @WARNING@ or @DEPRECATED@ pragma is.
    warning :: Maybe Span
  }
  deriving (Eq, Show)

-- | A type family instance, or a data family instance. A @newtype
-- instance@ is a data family instance too.
data FamFlavour
  = TypeFamilyInst
  | DataFamilyInst
  deriving (Eq, Show)

-- | How an instance is written. Another form is a signature change.
data FormKey
  = WrittenForm
  | StandaloneForm StrategyKey
  | ClauseForm StrategyKey
  deriving (Eq, Show)

-- | A deriving strategy. A via type is its token texts, its variables
-- renamed (see 'alphaMap').
data StrategyKey
  = NoStrategyKey
  | StockKey
  | NewtypeKey
  | AnyclassKey
  | ViaKey [Text]
  deriving (Eq, Show)

-- | One side of a module, as the units need it.
data SideSource = SideSource
  { lines :: SourceLines,
    parsed :: ParsedModule,
    settings :: ParseSettings,
    -- | The package facts its CPP used ('sameParse').
    used :: FactsUsed
  }

-- | The units of a module, in source order. A class comes before its
-- methods. Splices have no name: they're not units.
moduleUnits :: SideSource -> [Unit]
moduleUnits side = concatMap units side.parsed.declarations
  where
    units = \case
      TypeD t -> [plain TypeUnit t.info]
      ClassD c ->
        unit ClassUnit c.info (classExtent side c)
          : [plain MethodUnit m.info | m <- c.methods]
      ValueD v -> [plain ValueUnit v.info]
      PatSynD p -> [plain PatSynUnit p.info]
      InstanceD i -> [plain (InstanceUnit (formKey side i.form)) i.info]
      FamInstD f -> [plain (FamInstUnit (flavour f.form)) f.info]
      SpliceD _ -> []
    flavour = \case
      TypeInstance -> TypeFamilyInst
      DataInstance _ -> DataFamilyInst
      NewtypeInstance _ -> DataFamilyInst
    plain k info = unit k info info.extent
    unit k (info :: DeclInfo) e =
      Unit
        { id = info.id,
          kind = k,
          extent = e,
          warning = fmap (\(w :: WarningText) -> w.span) info.warning
        }

-- * Comparing

-- | How a matched pair changed (SPEC §4.6): the primary class, and if
-- the docs changed too.
data Change
  = SignatureChanged DocsAlso
  | BodyChanged DocsAlso
  | DocsChanged
  | FormattingOnly
  deriving (Eq, Show)

-- | Did the docs change too?
data DocsAlso = DocsSame | DocsChangedToo
  deriving (Eq, Show)

-- | How names compare.
data NameMode
  = -- | As written.
    AsWritten
  | -- | Some names on each side become placeholders: in code tokens,
    -- and as whole words in comments and docs. String and char
    -- literals stay as written. The text step is skipped, since the
    -- texts differ.
    WithPlaceholders (Pair Placeholders)

-- | Names to their placeholders, on one side. A placeholder starts
-- with a NUL, so it can't clash with a real name.
data Placeholders = Placeholders
  { -- | This side's names: plain code tokens, comments and docs.
    names :: Map Text Text,
    -- | Both sides' names, the same map on each side: for qualified
    -- code tokens. See 'lookupName'.
    qualified :: Map Text Text
  }

-- | A renamed pair: each side's own name is one placeholder.
ownNames :: Pair DeclId -> NameMode
ownNames ids = WithPlaceholders (fmap own ids)
  where
    own i = Placeholders {names = selfOf i, qualified = foldMap selfOf ids}
    selfOf i = maybe Map.empty (`Map.singleton` selfName) (declName i)

-- | An instance that follows renamed types: each old name (base) and its
-- new name (head) are one placeholder.
followedNames :: NonEmpty (Pair Text) -> NameMode
followedNames renames =
  WithPlaceholders
    Pair
      { base = side [(r.base, p) | (r, p) <- numbered],
        head = side [(r.head, p) | (r, p) <- numbered]
      }
  where
    side ns = Placeholders {names = Map.fromList ns, qualified = both}
    both = Map.fromList (concat [[(r.base, p), (r.head, p)] | (r, p) <- numbered])
    numbered =
      zip (NonEmpty.toList renames) ["\0t" <> Text.pack (show i) | i <- [0 :: Int ..]]

-- | No placeholders.
noPlaceholders :: Placeholders
noPlaceholders = Placeholders {names = Map.empty, qualified = Map.empty}

-- | Compare a base unit with a head unit. 'Nothing': untouched. See
-- Note [Semantic diff] in "HaskellReviewer.Core.SemanticDiff".
compareUnits :: NameMode -> SideSource -> SideSource -> Unit -> Unit -> Maybe Change
compareUnits mode bs hs b h
  | AsWritten <- mode,
    sameText
      && sameForm
      && (sameSettings || asWritten sb == asWritten sh) =
      Nothing
  | sameForm
      && instances
      && asWritten sb /= asWritten sh
      && asCompared sb == asCompared sh =
      Nothing
  | not sameForm || sb.head /= sh.head || sb.sigPragma /= sh.sigPragma =
      Just (SignatureChanged docsAlso)
  | sb.body /= sh.body || sb.bodyPragma /= sh.bodyPragma = Just (BodyChanged docsAlso)
  | docsDiffer = Just DocsChanged
  | otherwise = Just FormattingOnly
  where
    names = case mode of
      AsWritten -> Pair {base = noPlaceholders, head = noPlaceholders}
      WithPlaceholders p -> p
    sameText = partTexts bs b == partTexts hs h
    sameForm = formOf names.base b.kind == formOf names.head h.kind
    sameSettings = sameParse (bs.used <> hs.used) bs.settings hs.settings
    instances = isInstance b.kind && isInstance h.kind
    -- Lazy: when the text and form are the same (and the settings too),
    -- no stream is built.
    sb = streams names.base bs b
    sh = streams names.head hs h
    asWritten s = map (.token) s.allTokens
    asCompared s = map (.renamed) s.allTokens
    docsDiffer = sb.docs /= sh.docs
    docsAlso = if docsDiffer then DocsChangedToo else DocsSame

-- * Internal

-- | The form, for instances. The names in a via type become their
-- placeholders.
formOf :: Placeholders -> UnitKind -> Maybe FormKey
formOf ph = \case
  InstanceUnit f -> Just $ case f of
    StandaloneForm k -> StandaloneForm (strategy k)
    ClauseForm k -> ClauseForm (strategy k)
    WrittenForm -> WrittenForm
  _ -> Nothing
  where
    strategy = \case
      ViaKey ts -> ViaKey [fromMaybe t (lookupName ph t) | t <- ts]
      k -> k

-- | Written and standalone instances bind their own variables, so the
-- head can be renamed. A deriving clause's are the type's: not renamed.
renamesHead :: UnitKind -> Bool
renamesHead = \case
  InstanceUnit (ClauseForm _) -> False
  InstanceUnit _ -> True
  _ -> False

isInstance :: UnitKind -> Bool
isInstance = \case
  InstanceUnit _ -> True
  _ -> False

-- | The class minus its methods' parts: context, fundeps, associated
-- types, MINIMAL and the like. Each piece is cut down to its tokens, and
-- a piece with none goes: the space between methods is no one's.
classExtent :: SideSource -> ClassDecl -> Extent
classExtent side c =
  -- Never empty: the class starts with @class@ (or its docs), and no
  -- method part starts before that. The fallback is for the types.
  maybe c.info.extent mkExtent (NonEmpty.nonEmpty pieces)
  where
    cuts =
      sortOn
        start
        [p.span | m <- c.methods, p <- NonEmpty.toList m.info.extent.parts]
    pieces =
      [ Part {span = s, role = p.role}
      | p <- NonEmpty.toList c.info.extent.parts,
        piece <- cutSpan cuts p.span,
        Just s <- [toTokens piece]
      ]
    toTokens s = case tokensIn s side.parsed.tokens of
      [] -> Nothing
      t : ts ->
        let lastEnd = end (last (t : ts)).span
         in Just (between (start t.span) (min lastEnd (end s)))

-- | What is left of a span after cutting out others (sorted by start).
cutSpan :: [Span] -> Span -> [Span]
cutSpan cuts s = [x | x <- go (start s) inside, start x < end x]
  where
    inside = [c | c <- cuts, start c < end s, end c > start s]
    go from = \case
      [] -> [between from (end s)]
      c : cs -> between from (start c) : go (max from (end c)) cs

start :: Span -> (Line, Col)
start s = (s.startLine, s.startCol)

end :: Span -> (Line, Col)
end s = (s.endLine, s.endCol)

between :: (Line, Col) -> (Line, Col) -> Span
between (l1, c1) (l2, c2) =
  Span {startLine = l1, startCol = c1, endLine = l2, endCol = c2}

formKey :: SideSource -> InstanceForm -> FormKey
formKey side = \case
  ExplicitInstance _ -> WrittenForm
  StandaloneDeriving s -> StandaloneForm (strategy alpha s)
  -- A clause's variables are the type's: renaming them is no α.
  DerivedInstance d -> ClauseForm (strategy id d.strategy)
  where
    alpha ts = map (rename (alphaMap ts)) ts
    strategy renamed = \case
      NoStrategy -> NoStrategyKey
      StockStrategy -> StockKey
      NewtypeStrategy -> NewtypeKey
      AnyclassStrategy -> AnyclassKey
      ViaStrategy s ->
        let ts = [plainStream side t | t <- tokensIn s side.parsed.tokens, code t]
         in ViaKey [t.text | t <- renamed ts]

-- | Each part's text, in order.
partTexts :: SideSource -> Unit -> [Text]
partTexts side u = [sliceSpan side.lines p.span | p <- NonEmpty.toList u.extent.parts]

-- | A token's class and text.
data StreamToken = StreamToken
  { kind :: TokenClass,
    text :: Text
  }
  deriving (Eq)

-- | A token as it is, and as compared: in an instance's head, with the
-- variables renamed.
data Renamed = Renamed
  { token :: StreamToken,
    renamed :: StreamToken
  }

-- | What two units compare by, after the text. Instance heads are
-- renamed (see 'alphaMap'); all else is as written.
data Streams = Streams
  { -- | Head tokens, no comments or Haddock.
    head :: [StreamToken],
    -- | The @WARNING@ or @DEPRECATED@ pragma's tokens.
    sigPragma :: [StreamToken],
    -- | Body tokens, no comments or Haddock.
    body :: [StreamToken],
    -- | Other pragmas' tokens (@INLINE@, @SPECIALISE@, ...).
    bodyPragma :: [StreamToken],
    -- | Haddock tokens and the doc parts' texts.
    docs :: [Text],
    -- | Every token, comments too. Kind and text: an extension can make
    -- a name a keyword (@forall@, @pattern@).
    allTokens :: [Renamed]
  }

streams :: Placeholders -> SideSource -> Unit -> Streams
streams ph side u =
  Streams
    { head = [rename names (stream side t) | (HeadPart, t) <- toks, code t],
      sigPragma = [stream side t | (PragmaPart, t) <- toks, code t, inWarning t],
      body = [stream side t | (BodyPart, t) <- toks, code t],
      bodyPragma =
        [stream side t | (PragmaPart, t) <- toks, code t, not (inWarning t)],
      docs =
        map
          (inText ph)
          ( [sliceSpan side.lines t.span | (_, t) <- toks, t.kind == Haddock]
              <> [sliceSpan side.lines p.span | p <- parts, p.role == DocPart]
          ),
      allTokens =
        [ Renamed {token = stream side t, renamed = renameIn r t}
        | (r, t) <- toks
        ]
    }
  where
    parts = NonEmpty.toList u.extent.parts
    toks = [(p.role, t) | p <- parts, t <- tokensIn p.span tokens]
    tokens :: Tokens
    tokens = side.parsed.tokens
    stream s t = placeholder ph (plainStream s t)
    -- Instances: head tokens with the variables renamed.
    names
      | renamesHead u.kind = alphaMap [stream side t | (HeadPart, t) <- toks, code t]
      | otherwise = Map.empty
    renameIn r t
      | r == HeadPart = rename names (stream side t)
      | otherwise = stream side t
    inWarning (t :: Token) = case u.warning of
      Just w -> start t.span >= start w && start t.span < end w
      Nothing -> False

-- | A name as its placeholder: a token equal to it, qualified or not
-- (a tick is a token of its own, so @'Foo@ works too), or the name as a
-- whole word in a comment or Haddock. String and char literals (also
-- quasiquote bodies) stay as written: changing one is a change.
placeholder :: Placeholders -> StreamToken -> StreamToken
placeholder ph t
  | Map.null ph.names = t
  | t.kind `elem` [Comment, Haddock] = t {text = inText ph t.text}
  | t.kind `elem` [StringLit, CharLit] = t
  | Just p <- lookupName ph t.text = t {text = p}
  | otherwise = t

-- | The placeholder for a code token's text. A plain name uses this
-- side's names. A qualified name (@M.Foo@, @M.:+:@) keeps its qualifier,
-- and uses both sides' names: it may be another module's name, which
-- didn't change, so @M.lookup@ must match itself on both sides of a
-- rename of @lookup@, and @M.Foo@ must match @M.Bar@. Known limits: a
-- real change from @Api.Foo@ to @Api.Bar@ is hidden when @Foo@ is
-- renamed to @Bar@; @[Foo..]@ lexes as one qualified operator, so its
-- @Foo@ isn't replaced.
lookupName :: Placeholders -> Text -> Maybe Text
lookupName ph t = case Map.lookup t ph.names of
  Just p -> Just p
  Nothing -> do
    (q, n) <- unqualified t
    (q <>) <$> Map.lookup n ph.qualified

-- | A qualified name split after its last module part: @A.B.f@ is
-- @A.B.@ and @f@. Module parts start upper case.
unqualified :: Text -> Maybe (Text, Text)
unqualified = go ""
  where
    go q t = case Text.uncons t of
      Just (c, _)
        | isUpper c,
          (part, rest) <- Text.span wordChar t,
          Just ('.', n) <- Text.uncons rest,
          not (Text.null n) ->
            case go (q <> part <> ".") n of
              Just r -> Just r
              Nothing -> Just (q <> part <> ".", n)
      _ -> Nothing

-- | Each name as its placeholder, where it is a whole word of a text.
inText :: Placeholders -> Text -> Text
inText ph t = Map.foldrWithKey replaceName t ph.names

plainStream :: SideSource -> Token -> StreamToken
plainStream side t = StreamToken {kind = t.kind, text = sliceSpan side.lines t.span}

-- | Not a comment or Haddock.
code :: Token -> Bool
code t = t.kind `notElem` [Comment, Haddock]

-- | New names for the variables of an instance line (the tokens before
-- the first @where@): @v0@, @v1@... by first use, so
-- @Show a => Show (T a)@ and @Show b => Show (T b)@ are equal (D-20,
-- D-381). The rest of the head (associated instances, instance
-- signatures) uses the same names; the body is as written. Value-level
-- names in the head equal to a variable (a field of an associated data
-- instance, a method in an instance signature) are renamed too: rare,
-- and the same on both sides. The new
-- names start with a NUL, so they can't clash with a real one.
alphaMap :: [StreamToken] -> Map Text Text
alphaMap = go Map.empty
  where
    go seen = \case
      [] -> seen
      t : ts
        | t.kind == Keyword && t.text == "where" -> seen
        | t.kind == VarId,
          not (Map.member t.text seen) ->
            go (Map.insert t.text ("\0v" <> Text.pack (show (Map.size seen))) seen) ts
        | otherwise -> go seen ts

-- | A variable's new name, if it has one.
rename :: Map Text Text -> StreamToken -> StreamToken
rename names t
  | t.kind == VarId, Just n <- Map.lookup t.text names = t {text = n}
  | otherwise = t

-- * Renames

-- | The placeholder for the own name. Starts with a NUL, so it can't
-- clash with a real name.
selfName :: Text
selfName = "\0self"

-- | The tokens the similarity pass compares (SPEC §4.6.1): the extent's
-- tokens, no comments or Haddock, the own name as 'OwnName'.
similarityTokens :: SideSource -> Unit -> [SimToken]
similarityTokens side u =
  [ simToken (sliceSpan side.lines t.span)
  | p <- NonEmpty.toList u.extent.parts,
    t <- tokensIn p.span side.parsed.tokens,
    code t
  ]
  where
    simToken x
      | Just x == declName u.id = OwnName
      | otherwise = Word x

-- | 'replaceName' with 'selfName'.
replaceOwnName :: Text -> Text -> Text
replaceOwnName n = replaceName n selfName

-- | Put a placeholder for a name where it is a whole word of a text
-- (a comment, Haddock or a doc part; never a string literal): the
-- characters next to it can't be part of a name of its kind
-- (letters, digits, @_@ and @'@ for a name; symbols for an operator,
-- Unicode ones too). So @goal@ and @go'@ keep @go@, and @<+>>@ keeps
-- @<+>@. Haddock's @'go'@ quotes are fine, and so is @end.go@. A
-- possessive is fine too: @go's@ followed by a character that can't
-- be part of a name (@go'sx@ keeps it). Two special cases for qualified
-- names: @M.go@ (a dot after a word that starts upper case) is another
-- module's @go@, and @Foo.lookup@ (a dot and a name after it) uses
-- @Foo@ as a module, not the type: both stay. Linear in the text: one
-- walk with 'Text.breakOn'. Known limit: a real name @foo's@ in a
-- comment reads as @foo@ and a possessive.
replaceName :: Text -> Text -> Text -> Text
replaceName n new t
  | Text.null n = t
  | otherwise = Text.concat (go noContext t)
  where
    len = Text.length n
    go ctx rest = case Text.breakOn n rest of
      (pre, match)
        | Text.null match -> [rest]
        | otherwise ->
            let before = feed ctx pre
                after = Text.drop len match
                put = if wholeWord before after then new else n
             in pre : put : go (feed before n) after
    wholeWord ctx after =
      let -- Haddock's quote: a @'@ that doesn't end a name.
          quoted = ctx.last == Just '\'' && not (maybe False nameChar ctx.beforeLast)
          okBefore =
            quoted || (not (qualifiedBy ctx) && not (maybe False nameChar ctx.last))
          okAfter = case Text.unpack (Text.take 3 after) of
            '\'' : _ | quoted -> True
            '\'' : 's' : rest | not symbolic -> all (not . wordChar) rest
            '.' : c : _ | not symbolic && (isAlpha c || c == '_') -> False
            c : _ -> not (nameChar c)
            [] -> True
       in okBefore && okAfter
    -- Right after a dot that follows a word starting upper case.
    qualifiedBy ctx =
      not symbolic && ctx.last == Just '.' && maybe False isUpper ctx.qualifier
    symbolic = isSym n
    nameChar c
      | symbolic = operatorChar c
      | otherwise = wordChar c

-- | What 'replaceName' needs to know of the text before a match.
data Context = Context
  { last :: Maybe Char,
    beforeLast :: Maybe Char,
    -- | The first character of the word the text ends with.
    word :: Maybe Char,
    -- | If the text ends with a dot: the first character of the word
    -- before it.
    qualifier :: Maybe Char
  }

noContext :: Context
noContext =
  Context {last = Nothing, beforeLast = Nothing, word = Nothing, qualifier = Nothing}

-- | The context after some more text.
feed :: Context -> Text -> Context
feed = Text.foldl' step
  where
    step ctx c =
      Context
        { last = Just c,
          beforeLast = ctx.last,
          word = wordStart ctx c,
          qualifier = if c == '.' then ctx.word else Nothing
        }
    wordStart ctx c
      | not (wordChar c) = Nothing
      | maybe False wordChar ctx.last = ctx.word
      | otherwise = Just c

-- | Part of a name: letters, digits, @_@ and @'@.
wordChar :: Char -> Bool
wordChar c = isAlphaNum c || c == '_' || c == '\''
