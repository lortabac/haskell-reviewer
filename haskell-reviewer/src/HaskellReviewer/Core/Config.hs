-- | The user config file, config.toml (SPEC §7). Pure: the caller reads
-- the file. The @[ui]@ and @[diff]@ tables.
module HaskellReviewer.Core.Config
  ( -- * Types
    Theme (..),
    SidebarView (..),
    DiffLayout (..),
    SidebarWidth,
    UiDefaults (..),
    DiffDefaults (..),
    Config (..),
    ParsedConfig (..),
    ConfigWarning (..),

    -- * Defaults
    builtinDefaults,
    builtinDiffDefaults,
    builtinConfig,

    -- * Sidebar width
    sidebarWidth,
    defaultSidebarWidth,
    sidebarWidthRem,
    sidebarWidthExpected,

    -- * Parsing
    parseConfig,
    renderConfigWarning,

    -- * TOML, for other config files
    Warn,
    walkToml,
    typeName,
    quoted,

    -- * Names
    themeName,
    themeFromName,
    sidebarName,
    sidebarFromName,
    diffLayoutName,
    diffLayoutFromName,
  )
where

import Data.Char (isControl, ord)
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Text qualified as Text
import HaskellReviewer.Core.DeclSimilarity
  ( RenameThreshold,
    defaultRenameThreshold,
    renameThreshold,
    thresholdValue,
  )
import HaskellReviewer.Core.Span (Col (..), Line (..))
import Numeric (showFFloat, showHex)
import Toml.Semantics
  ( SemanticError (..),
    SemanticErrorKind (..),
    Table' (..),
    Value' (..),
    semantics,
    valueAnn,
  )
import Toml.Syntax (Located (..), Position (..), parseRawToml)

{- Note [Config file]

D-199. config.toml is read once at start and never written. It has
two tables:

  [ui]
  theme = "system"        # system, light or dark
  exported-only = false
  sidebar = "auto"        # auto, modules or files
  single-key-shortcuts = true
  changed-only = false    # diff mode: only changed entries in the sidebar
  diff-layout = "unified" # unified or split (side by side)
  sidebar-hidden = false  # hide the sidebar
  sidebar-width = 18      # in rem, 12 to 400
  diff-follows-focus = false # Changes view: j/k and landings open the
                             # entry's diff (only here, not in the page)

  [diff]
  rename-threshold = 0.8  # in (0, 1]; 1 may be written as an integer

The [ui] keys are defaults: what the user picks in the page (ui.json)
wins. The exception is diff-follows-focus: only config.toml sets it
(D-409). [diff] is for the Changes view (SPEC §4.6.1, D-382).

A bad file is never fatal. Each problem is a warning with line and
column, and the program goes on:

- a TOML syntax error, or a key set twice: the whole file is ignored;
- a known key with a bad type or value: that key keeps its default;
- an unknown key or table: ignored.

We walk the table ourselves instead of using Toml.decode, so each
warning gets its own position and one bad key doesn't spoil the rest.
Columns follow Note [Span convention] in "HaskellReviewer.Core.Span": a
tab is one column, and a BOM at the start doesn't count (we drop it).
Control characters in messages are escaped, so a file can't send
escape sequences to the terminal.
-}

-- | The colour theme.
data Theme
  = -- | Follow the OS.
    ThemeSystem
  | ThemeLight
  | ThemeDark
  deriving (Eq, Show)

-- | What the sidebar shows (D-111).
data SidebarView
  = -- | Modules if the project has any, else Files.
    SidebarAuto
  | SidebarModules
  | SidebarFiles
  deriving (Eq, Show)

-- | How the diff view lays out its rows (D-345).
data DiffLayout
  = LayoutUnified
  | -- | Side by side.
    LayoutSplit
  deriving (Eq, Show)

-- | The sidebar's width in rem, 12 to 400 (D-417).
newtype SidebarWidth = SidebarWidth Double
  deriving (Eq, Show)

-- | A width, if the number is from 12 to 400.
sidebarWidth :: Double -> Maybe SidebarWidth
sidebarWidth x
  | x >= minWidth && x <= maxWidth = Just (SidebarWidth x)
  | otherwise = Nothing

-- | "a number from 12 to 400", for messages.
sidebarWidthExpected :: Text
sidebarWidthExpected =
  "a number from " <> showNumber minWidth <> " to " <> showNumber maxWidth

-- | A number for the user: @24@, @22.5@, @0.001@, @inf@ (as in TOML).
-- Never @24.0@ or @1.0e-3@.
showNumber :: Double -> Text
showNumber x
  | isNaN x = "nan"
  | isInfinite x = if x > 0 then "inf" else "-inf"
  | abs x >= 1e15 = Text.pack (show x)
  | x == fromInteger n = Text.pack (show n)
  | otherwise = Text.pack (showFFloat Nothing x "")
  where
    n = round x :: Integer

-- | 18rem.
defaultSidebarWidth :: SidebarWidth
defaultSidebarWidth = SidebarWidth 18

-- | The number, in rem.
sidebarWidthRem :: SidebarWidth -> Double
sidebarWidthRem (SidebarWidth x) = x

-- | The @[ui]@ table: defaults for the page's preferences.
data UiDefaults = UiDefaults
  { theme :: !Theme,
    exportedOnly :: !Bool,
    sidebar :: !SidebarView,
    -- | Single-key shortcuts (@j@, @/@) on. SPEC §5.3, D-45.
    singleKeyShortcuts :: !Bool,
    -- | Diff mode: the sidebar shows only changed entries. D-336.
    changedOnly :: !Bool,
    -- | Diff view layout. D-345.
    diffLayout :: !DiffLayout,
    -- | The sidebar is hidden. D-363.
    sidebarHidden :: !Bool,
    -- | The sidebar's width. D-417.
    sidebarWidth :: !SidebarWidth,
    -- | Changes view: moving to an entry shows its diff. Only here, not in
    -- ui.json. D-404, D-409.
    diffFollowsFocus :: !Bool
  }
  deriving (Eq, Show)

-- | The @[diff]@ table.
newtype DiffDefaults = DiffDefaults
  { -- | How alike a removed and an added declaration must be to pair
    -- as a rename. SPEC §4.6.1.
    renameThreshold :: RenameThreshold
  }
  deriving (Eq, Show)

-- | The [ui] and [diff] settings.
data Config = Config
  { ui :: !UiDefaults,
    diff :: !DiffDefaults
  }
  deriving (Eq, Show)

-- | What a config file gives.
data ParsedConfig = ParsedConfig
  { config :: !Config,
    -- | In file order.
    warnings :: ![ConfigWarning]
  }
  deriving (Eq, Show)

-- | One problem in the file.
data ConfigWarning = ConfigWarning
  { line :: !Line,
    column :: !Col,
    message :: !Text
  }
  deriving (Eq, Show)

-- | What we use with no config file.
builtinDefaults :: UiDefaults
builtinDefaults =
  UiDefaults
    { theme = ThemeSystem,
      exportedOnly = False,
      sidebar = SidebarAuto,
      singleKeyShortcuts = True,
      changedOnly = False,
      diffLayout = LayoutUnified,
      sidebarHidden = False,
      sidebarWidth = defaultSidebarWidth,
      diffFollowsFocus = False
    }

-- | The @[diff]@ table with no config file.
builtinDiffDefaults :: DiffDefaults
builtinDiffDefaults = DiffDefaults {renameThreshold = defaultRenameThreshold}

-- | Both tables with no config file.
builtinConfig :: Config
builtinConfig = Config {ui = builtinDefaults, diff = builtinDiffDefaults}

-- | The defaults from a config file, and its problems. See Note
-- [Config file].
parseConfig :: Text -> ParsedConfig
parseConfig text =
  ParsedConfig
    { config = Config {ui = found.uiTable, diff = found.diffTable},
      warnings = ws
    }
  where
    (found, ws) = walkToml builtin walk text
    builtin = Found {uiTable = builtinDefaults, diffTable = builtinDiffDefaults}
    walk (MkTable top) = Map.foldlWithKey' topKey (builtin, []) top

-- | A problem and where it is, before we fix the column.
type Warn = (Position, Text)

-- | Parse TOML and walk its top table. The walk gives a value and its
-- warnings, in any order. A syntax error or a key set twice: the
-- default, and one warning. See Note [Config file].
walkToml :: a -> (Table' Position -> (a, [Warn])) -> Text -> (a, [ConfigWarning])
walkToml def walk input = case parseRawToml text of
  Left (Located pos msg) -> (def, [warning (pos, Text.pack msg <> "; file ignored")])
  Right exprs -> case semantics exprs of
    Left err -> (def, [warning (err.errorAnn, semanticMessage err <> "; file ignored")])
    Right top ->
      let (x, ws) = walk top
       in (x, map warning (sortOn (posIndex . fst) ws))
  where
    -- Editors on Windows may add one.
    text = fromMaybe input (Text.stripPrefix "\xFEFF" input)
    -- Where each line starts, in code points: toml-parser counts a tab
    -- as up to 8 columns, we count it as one.
    starts =
      Seq.fromList (scanl (+) 0 (map ((+ 1) . Text.length) (Text.splitOn "\n" text)))
    warning (Position i l _, msg) =
      ConfigWarning
        { line = Line (fromIntegral l),
          column = Col (fromIntegral (i - fromMaybe 0 (Seq.lookup (l - 1) starts) + 1)),
          message = escapeControls msg
        }
    posIndex (Position i _ _) = i

-- | @\<path>:\<line>:\<col>: \<message>@.
renderConfigWarning :: FilePath -> ConfigWarning -> Text
renderConfigWarning path w@ConfigWarning {line = Line l, column = Col c} =
  Text.pack path
    <> ":"
    <> Text.pack (show l)
    <> ":"
    <> Text.pack (show c)
    <> ": "
    <> w.message

-- | As in config.toml and on the wire.
themeName :: Theme -> Text
themeName = \case
  ThemeSystem -> "system"
  ThemeLight -> "light"
  ThemeDark -> "dark"

-- | The other way round.
themeFromName :: Text -> Maybe Theme
themeFromName = \case
  "system" -> Just ThemeSystem
  "light" -> Just ThemeLight
  "dark" -> Just ThemeDark
  _ -> Nothing

-- | As in config.toml and on the wire.
sidebarName :: SidebarView -> Text
sidebarName = \case
  SidebarAuto -> "auto"
  SidebarModules -> "modules"
  SidebarFiles -> "files"

-- | The other way round.
sidebarFromName :: Text -> Maybe SidebarView
sidebarFromName = \case
  "auto" -> Just SidebarAuto
  "modules" -> Just SidebarModules
  "files" -> Just SidebarFiles
  _ -> Nothing

-- | As in config.toml and on the wire.
diffLayoutName :: DiffLayout -> Text
diffLayoutName = \case
  LayoutUnified -> "unified"
  LayoutSplit -> "split"

-- | The other way round.
diffLayoutFromName :: Text -> Maybe DiffLayout
diffLayoutFromName = \case
  "unified" -> Just LayoutUnified
  "split" -> Just LayoutSplit
  _ -> Nothing

-- * Internal

-- | Both tables, while walking. Own field names: @diff@ would clash
-- with 'Config' in record updates.
data Found = Found
  { uiTable :: UiDefaults,
    diffTable :: DiffDefaults
  }

-- | The values so far, and the warnings, in no order.
type Acc = (Found, [Warn])

topKey :: Acc -> Text -> (Position, Value' Position) -> Acc
topKey acc key (keyPos, value) = case (key, value) of
  ("ui", Table' _ (MkTable ui)) -> Map.foldlWithKey' uiKey acc ui
  ("ui", _) -> warn acc keyPos ("ui must be a table, got " <> typeName value)
  ("diff", Table' _ (MkTable d)) -> Map.foldlWithKey' diffKey acc d
  ("diff", _) -> warn acc keyPos ("diff must be a table, got " <> typeName value)
  (_, Table' _ _) -> warn acc keyPos ("unknown table [" <> key <> "]")
  _ -> warn acc keyPos ("unknown key " <> quoted key)

uiKey :: Acc -> Text -> (Position, Value' Position) -> Acc
uiKey acc@(found, ws) key (keyPos, value) = case key of
  "theme" -> enum themeFromName "system, light or dark" (\t -> d {theme = t})
  "sidebar" -> enum sidebarFromName "auto, modules or files" (\s -> d {sidebar = s})
  "exported-only" -> bool (\b -> d {exportedOnly = b})
  "single-key-shortcuts" -> bool (\b -> d {singleKeyShortcuts = b})
  "changed-only" -> bool (\b -> d {changedOnly = b})
  "diff-layout" ->
    enum diffLayoutFromName "unified or split" (\l -> d {diffLayout = l})
  "sidebar-hidden" -> bool (\b -> d {sidebarHidden = b})
  "sidebar-width" -> case value of
    Double' pos x -> width pos x (showNumber x)
    Integer' pos n -> width pos (fromInteger n) (Text.pack (show n))
    _ -> wrongType "a number"
  "diff-follows-focus" -> bool (\b -> d {diffFollowsFocus = b})
  _ -> case value of
    Table' _ _ -> warn acc keyPos ("unknown table [ui." <> key <> "]")
    _ -> warn acc keyPos ("unknown key " <> quoted ("ui." <> key))
  where
    d = found.uiTable
    enum :: (Text -> Maybe a) -> Text -> (a -> UiDefaults) -> Acc
    enum fromName expected set = case value of
      Text' pos t -> case fromName t of
        Just x -> (found {uiTable = set x}, ws)
        Nothing ->
          warn acc pos $
            "ui." <> key <> ": unknown value " <> quoted t <> ", expected " <> expected
      _ -> wrongType "a string"
    bool set = case value of
      Bool' _ b -> (found {uiTable = set b}, ws)
      _ -> wrongType "a boolean"
    wrongType expected =
      warn acc (valueAnn value) $
        "ui." <> key <> ": expected " <> expected <> ", got " <> typeName value
    width pos x shown = case sidebarWidth x of
      Just w -> (found {uiTable = d {sidebarWidth = w}}, ws)
      Nothing ->
        warn acc pos $
          "ui.sidebar-width: "
            <> shown
            <> " is out of range, expected "
            <> sidebarWidthExpected
            <> "; keeping "
            <> showNumber (sidebarWidthRem defaultSidebarWidth)

diffKey :: Acc -> Text -> (Position, Value' Position) -> Acc
diffKey acc@(found, ws) key (keyPos, value) = case key of
  "rename-threshold" -> case value of
    Double' pos x -> threshold pos x (Text.pack (show x))
    Integer' pos n -> threshold pos (fromInteger n) (Text.pack (show n))
    _ ->
      warn acc (valueAnn value) $
        "diff.rename-threshold: expected a number, got " <> typeName value
  _ -> case value of
    Table' _ _ -> warn acc keyPos ("unknown table [diff." <> key <> "]")
    _ -> warn acc keyPos ("unknown key " <> quoted ("diff." <> key))
  where
    threshold pos x shown = case renameThreshold x of
      Just t -> (found {diffTable = DiffDefaults {renameThreshold = t}}, ws)
      Nothing ->
        warn acc pos $
          "diff.rename-threshold: "
            <> shown
            <> " is out of range, expected a number in (0, 1]; keeping "
            <> Text.pack (show (thresholdValue defaultRenameThreshold))

-- | The sidebar width's range, in rem.
minWidth, maxWidth :: Double
minWidth = 12
maxWidth = 400

warn :: Acc -> Position -> Text -> Acc
warn (d, ws) pos msg = (d, (pos, msg) : ws)

-- | Control characters (C0, DEL, C1) as @\\xNN@.
escapeControls :: Text -> Text
escapeControls = Text.concatMap $ \ch ->
  if isControl ch
    then "\\x" <> Text.justifyRight 2 '0' (Text.pack (showHex (ord ch) ""))
    else Text.singleton ch

-- | In double quotes, for messages.
quoted :: Text -> Text
quoted t = "\"" <> t <> "\""

semanticMessage :: SemanticError Position -> Text
semanticMessage err =
  "key " <> quoted err.errorKey <> case err.errorKind of
    AlreadyAssigned -> " is set twice"
    ClosedTable -> " is a table that is already closed"
    ImplicitlyTable -> " is already a table"

-- | TOML's names for value types.
typeName :: Value' a -> Text
typeName = \case
  Integer' _ _ -> "an integer"
  Double' _ _ -> "a float"
  List' _ _ -> "an array"
  Table' _ _ -> "a table"
  Bool' _ _ -> "a boolean"
  Text' _ _ -> "a string"
  TimeOfDay' _ _ -> "a time"
  ZonedTime' _ _ -> "a date-time"
  LocalTime' _ _ -> "a date-time"
  Day' _ _ -> "a date"
