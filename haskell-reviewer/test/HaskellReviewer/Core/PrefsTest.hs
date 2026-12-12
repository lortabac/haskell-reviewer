-- | Preferences: precedence, ui.json and POST bodies. The ui.json
-- goldens are in fixtures/prefs (one level up: tests run from the
-- package dir).
module HaskellReviewer.Core.PrefsTest (tests) where

import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.List (sort)
import Data.Text (Text)
import HaskellReviewer.Core.Config
  ( DiffLayout (..),
    SidebarView (..),
    Theme (..),
    UiDefaults (..),
    builtinDefaults,
  )
import HaskellReviewer.Core.Prefs
import Hedgehog (Gen, Property, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import System.Directory qualified as Dir
import System.FilePath (takeExtension)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Golden (goldenVsString)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "Prefs"
    [ testCase "precedence: ui.json over config over built-in, per key" $ do
        let config =
              UiDefaults
                { theme = ThemeDark,
                  exportedOnly = True,
                  sidebar = SidebarFiles,
                  singleKeyShortcuts = True,
                  changedOnly = False,
                  diffLayout = LayoutUnified,
                  sidebarHidden = False,
                  diffFollowsFocus = True
                }
            configOff =
              UiDefaults
                { theme = ThemeDark,
                  exportedOnly = True,
                  sidebar = SidebarFiles,
                  singleKeyShortcuts = False,
                  changedOnly = True,
                  diffLayout = LayoutSplit,
                  sidebarHidden = True,
                  diffFollowsFocus = False
                }
        effective builtinDefaults noPrefs @?= eff ThemeSystem False SidebarAuto
        let offEff =
              followsEff False . hiddenEff True . layoutEff LayoutSplit $
                changedEff True (shortcutsEff False (eff ThemeDark True SidebarFiles))
        effective configOff noPrefs @?= offEff
        effective configOff (withFollows (Just True) noPrefs)
          @?= followsEff True offEff
        effective config (withFollows (Just False) noPrefs)
          @?= followsEff False (eff ThemeDark True SidebarFiles)
        effective configOff (withHidden (Just False) noPrefs)
          @?= hiddenEff False offEff
        effective
          configOff
          (withChangedOnly (Just False) (withShortcuts (Just True) noPrefs))
          @?= followsEff
            False
            (hiddenEff True (layoutEff LayoutSplit (eff ThemeDark True SidebarFiles)))
        effective config (withChangedOnly (Just True) noPrefs)
          @?= changedEff True (eff ThemeDark True SidebarFiles)
        effective config (withLayout (Just LayoutSplit) noPrefs)
          @?= layoutEff LayoutSplit (eff ThemeDark True SidebarFiles)
        effective configOff (withLayout (Just LayoutUnified) noPrefs)
          @?= layoutEff LayoutUnified offEff
        effective config (withHidden (Just True) noPrefs)
          @?= hiddenEff True (eff ThemeDark True SidebarFiles)
        effective config (withShortcuts (Just False) noPrefs)
          @?= shortcutsEff False (eff ThemeDark True SidebarFiles)
        effective config noPrefs @?= eff ThemeDark True SidebarFiles
        effective config (prefsOf (Just ThemeLight) Nothing Nothing)
          @?= eff ThemeLight True SidebarFiles
        effective config (prefsOf Nothing (Just False) Nothing)
          @?= eff ThemeDark False SidebarFiles
        effective config (prefsOf Nothing Nothing (Just SidebarModules))
          @?= eff ThemeDark True SidebarModules,
      testCase "applyPatch: the patch's keys win, the others stay" $ do
        patch <- decoded "{\"theme\":\"light\",\"sidebar\":\"files\"}"
        applyPatch patch (prefsOf (Just ThemeDark) (Just True) Nothing)
          @?= prefsOf (Just ThemeLight) (Just True) (Just SidebarFiles),
      testCase "decodePatch: good ones" $ do
        p1 <- decoded "{\"exportedOnly\":false}"
        patchPrefs p1 @?= prefsOf Nothing (Just False) Nothing
        p2 <-
          decoded " {\"theme\":\"system\",\"exportedOnly\":true,\"sidebar\":\"auto\"} \n"
        patchPrefs p2 @?= prefsOf (Just ThemeSystem) (Just True) (Just SidebarAuto)
        p3 <- decoded "{\"singleKeyShortcuts\":false}"
        patchPrefs p3 @?= withShortcuts (Just False) noPrefs
        patchKeys p3 @?= ["singleKeyShortcuts"]
        p4 <- decoded "{\"changedOnly\":true,\"theme\":\"dark\"}"
        patchPrefs p4
          @?= withChangedOnly (Just True) (prefsOf (Just ThemeDark) Nothing Nothing)
        patchKeys p4 @?= ["theme", "changedOnly"]
        p5 <- decoded "{\"diffLayout\":\"split\"}"
        patchPrefs p5 @?= withLayout (Just LayoutSplit) noPrefs
        patchKeys p5 @?= ["diffLayout"]
        p6 <- decoded "{\"sidebarHidden\":true}"
        patchPrefs p6 @?= withHidden (Just True) noPrefs
        patchKeys p6 @?= ["sidebarHidden"]
        p7 <- decoded "{\"diffFollowsFocus\":false,\"sidebarHidden\":false}"
        patchPrefs p7 @?= withFollows (Just False) (withHidden (Just False) noPrefs)
        patchKeys p7 @?= ["sidebarHidden", "diffFollowsFocus"],
      testCase "decodePatch: bad ones, with a reason" $
        mapM_
          ( \(body, why) ->
              (body, renderPatchError <$> firstOf (decodePatch body)) @?= (body, Just why)
          )
          [ ("", "the body is not JSON"),
            ("{", "the body is not JSON"),
            ("{\"theme\":\"dark\"} x", "the body is not JSON"),
            ("[]", "the body is not a JSON object"),
            ("null", "the body is not a JSON object"),
            ("{}", "no preference to set"),
            ("{\"version\":1}", "unknown preference \"version\""),
            ("{\"theme\":\"dark\",\"font\":1}", "unknown preference \"font\""),
            ("{\"theme\":\"blue\"}", badTheme),
            ("{\"theme\":\"Dark\"}", badTheme),
            ("{\"theme\":null}", badTheme),
            ("{\"exportedOnly\":\"true\"}", "exportedOnly: expected true or false"),
            ("{\"exportedOnly\":1}", "exportedOnly: expected true or false"),
            ("{\"sidebar\":[]}", badSidebar),
            ("{\"singleKeyShortcuts\":\"off\"}", badShortcuts),
            ("{\"singleKeyShortcuts\":null}", badShortcuts),
            ("{\"singleKeyShortcuts\":0}", badShortcuts),
            ("{\"changedOnly\":\"yes\"}", "changedOnly: expected true or false"),
            ("{\"changedOnly\":[]}", "changedOnly: expected true or false"),
            ("{\"diffLayout\":\"wide\"}", badLayout),
            ("{\"diffLayout\":\"Split\"}", badLayout),
            ("{\"diffLayout\":true}", badLayout),
            ("{\"sidebarHidden\":\"yes\"}", "sidebarHidden: expected true or false"),
            ("{\"diffFollowsFocus\":1}", "diffFollowsFocus: expected true or false"),
            ("{\"diffFollowsFocus\":null}", "diffFollowsFocus: expected true or false")
          ],
      testCase "ui.json: unknown keys and values we don't understand are kept" $
        decodePrefsFile
          "{\"version\":1,\"theme\":\"dark\",\"zoom\":1.5,\"exportedOnly\":\"yes\",\
          \\"layout\":{\"a\":[1,null]}}"
          @?= Right
            ( PrefsCurrent
                DecodedPrefs
                  { file =
                      PrefsFile
                        { prefs = prefsOf (Just ThemeDark) Nothing Nothing,
                          others =
                            KeyMap.fromList
                              [ ("zoom", Aeson.Number 1.5),
                                ("exportedOnly", Aeson.String "yes"),
                                ("layout", Aeson.object [("a", Aeson.toJSON nums)])
                              ]
                        },
                    oddValues =
                      [BadValue {key = "exportedOnly", expected = "true or false"}]
                  }
            ),
      testCase "ui.json: a value kept as is goes when a patch sets its key" $ do
        let bytes = "{\"version\":1,\"theme\":\"high-contrast\",\"sidebar\":1}"
        d <- either assertFailure pure (current bytes)
        encodePrefsFile d.file
          @?= "{\"version\":1,\"sidebar\":1,\"theme\":\"high-contrast\"}\n"
        patch <- decoded "{\"theme\":\"dark\"}"
        encodePrefsFile (applyPatchFile patch d.file)
          @?= "{\"version\":1,\"theme\":\"dark\",\"sidebar\":1}\n",
      testCase "ui.json: bad files" $
        mapM_
          ( \(bytes, bad) ->
              (bytes, firstOf (decodePrefsFile bytes)) @?= (bytes, Just bad)
          )
          [ ("[]", PrefsNotObject),
            ("1", PrefsNotObject),
            ("{}", PrefsBadVersion),
            ("{\"theme\":\"dark\"}", PrefsBadVersion),
            ("{\"version\":0}", PrefsBadVersion),
            ("{\"version\":-3}", PrefsBadVersion),
            ("{\"version\":\"1\"}", PrefsBadVersion),
            ("{\"version\":null}", PrefsBadVersion)
          ],
      testCase "ui.json: a newer version, with the keys we understand" $ do
        decodePrefsFile "{\"version\":2}" @?= Right (PrefsNewer noPrefs)
        decodePrefsFile "{\"version\":1.5,\"theme\":\"dark\",\"sidebar\":\"wide\"}"
          @?= Right (PrefsNewer (prefsOf (Just ThemeDark) Nothing Nothing)),
      testCase "ui.json: not JSON" $
        case decodePrefsFile "{\"version\":1," of
          Left (PrefsNotJson _) -> pure ()
          other -> assertFailure (show other),
      testProperty "ui.json: encode then decode gives the same" roundTrip,
      goldens
    ]

-- | encodePrefsFile's order: version, our keys, the others sorted.
goldens :: TestTree
goldens =
  testGroup "ui.json fixtures" $
    testCase "every fixture has a test, and the other way round" noStale
      : [ goldenVsString name (fixtureDir <> name <> ".json") (pure (encodePrefsFile f))
        | (name, f) <- cases
        ]
  where
    cases =
      [ ("empty", emptyPrefsFile),
        ( "full",
          PrefsFile
            { prefs =
                withFollows (Just False) . withHidden (Just True) $
                  withLayout (Just LayoutSplit) . withChangedOnly (Just True) $
                    withShortcuts
                      (Just False)
                      (prefsOf (Just ThemeLight) (Just False) (Just SidebarModules)),
              others =
                KeyMap.fromList
                  [("zz", Aeson.Bool True), ("aa", Aeson.String "x"), ("mm", Aeson.Null)]
            }
        ),
        ( "others-only",
          PrefsFile
            { prefs = noPrefs,
              others = KeyMap.fromList [("future", Aeson.object [("b", "1"), ("a", "2")])]
            }
        )
      ]
    noStale = do
      files <- Dir.listDirectory fixtureDir
      sort [f | f <- files, takeExtension f == ".json"]
        @?= sort [n <> ".json" | (n, _) <- cases]

fixtureDir :: FilePath
fixtureDir = "../fixtures/prefs/"

roundTrip :: Property
roundTrip = property $ do
  file <- forAll genFile
  decodePrefsFile (LBS.toStrict (encodePrefsFile file))
    === Right (PrefsCurrent DecodedPrefs {file = file, oddValues = []})

genFile :: Gen PrefsFile
genFile = do
  theme <- Gen.maybe (Gen.element [ThemeSystem, ThemeLight, ThemeDark])
  exportedOnly <- Gen.maybe Gen.bool
  sidebar <- Gen.maybe (Gen.element [SidebarAuto, SidebarModules, SidebarFiles])
  shortcuts <- Gen.maybe Gen.bool
  changed <- Gen.maybe Gen.bool
  layout <- Gen.maybe (Gen.element [LayoutUnified, LayoutSplit])
  hidden <- Gen.maybe Gen.bool
  follows <- Gen.maybe Gen.bool
  others <- Gen.list (Range.linear 0 5) ((,) <$> genKey <*> genValue)
  pure
    PrefsFile
      { prefs =
          Prefs
            { theme = theme,
              exportedOnly = exportedOnly,
              sidebar = sidebar,
              singleKeyShortcuts = shortcuts,
              changedOnly = changed,
              diffLayout = layout,
              sidebarHidden = hidden,
              diffFollowsFocus = follows
            },
        others = KeyMap.fromList [(Key.fromText k, v) | (k, v) <- others]
      }
  where
    genKey :: Gen Text
    genKey =
      Gen.filter
        (`notElem` ours)
        (Gen.text (Range.linear 0 8) Gen.unicode)
    ours =
      [ "version",
        "theme",
        "exportedOnly",
        "sidebar",
        "singleKeyShortcuts",
        "changedOnly",
        "diffLayout",
        "sidebarHidden",
        "diffFollowsFocus"
      ]
    genValue =
      Gen.choice
        [ pure Aeson.Null,
          Aeson.Bool <$> Gen.bool,
          Aeson.String <$> Gen.text (Range.linear 0 10) Gen.unicode,
          Aeson.toJSON <$> Gen.int (Range.linear (-1000) 1000),
          Aeson.toJSON <$> Gen.list (Range.linear 0 3) Gen.bool
        ]

decoded :: ByteString -> IO PrefsPatch
decoded body = either (assertFailure . show) pure (decodePatch body)

-- | A version 1 ui.json.
current :: ByteString -> Either String DecodedPrefs
current bytes = case decodePrefsFile bytes of
  Right (PrefsCurrent d) -> Right d
  other -> Left (show other)

firstOf :: Either a b -> Maybe a
firstOf = either Just (const Nothing)

badTheme :: Text
badTheme = "theme: expected one of \"system\", \"light\", \"dark\""

badSidebar :: Text
badSidebar = "sidebar: expected one of \"auto\", \"modules\", \"files\""

badLayout :: Text
badLayout = "diffLayout: expected one of \"unified\", \"split\""

badShortcuts :: Text
badShortcuts = "singleKeyShortcuts: expected true or false"

nums :: [Maybe Int]
nums = [Just 1, Nothing]

-- | Shortcuts on, changed only off, layout unified, sidebar shown, diff
-- follows focus: the defaults.
eff :: Theme -> Bool -> SidebarView -> Effective
eff t e s =
  Effective
    { theme = t,
      exportedOnly = e,
      sidebar = s,
      singleKeyShortcuts = True,
      changedOnly = False,
      diffLayout = LayoutUnified,
      sidebarHidden = False,
      diffFollowsFocus = True
    }

shortcutsEff :: Bool -> Effective -> Effective
shortcutsEff k e =
  Effective
    { theme = e.theme,
      exportedOnly = e.exportedOnly,
      sidebar = e.sidebar,
      singleKeyShortcuts = k,
      changedOnly = e.changedOnly,
      diffLayout = e.diffLayout,
      sidebarHidden = e.sidebarHidden,
      diffFollowsFocus = e.diffFollowsFocus
    }

changedEff :: Bool -> Effective -> Effective
changedEff c e =
  Effective
    { theme = e.theme,
      exportedOnly = e.exportedOnly,
      sidebar = e.sidebar,
      singleKeyShortcuts = e.singleKeyShortcuts,
      changedOnly = c,
      diffLayout = e.diffLayout,
      sidebarHidden = e.sidebarHidden,
      diffFollowsFocus = e.diffFollowsFocus
    }

layoutEff :: DiffLayout -> Effective -> Effective
layoutEff l e =
  Effective
    { theme = e.theme,
      exportedOnly = e.exportedOnly,
      sidebar = e.sidebar,
      singleKeyShortcuts = e.singleKeyShortcuts,
      changedOnly = e.changedOnly,
      diffLayout = l,
      sidebarHidden = e.sidebarHidden,
      diffFollowsFocus = e.diffFollowsFocus
    }

-- | Prefs with these keys; the others not set.
-- Record updates would be ambiguous here.
prefsOf :: Maybe Theme -> Maybe Bool -> Maybe SidebarView -> Prefs
prefsOf t e s =
  Prefs
    { theme = t,
      exportedOnly = e,
      sidebar = s,
      singleKeyShortcuts = Nothing,
      changedOnly = Nothing,
      diffLayout = Nothing,
      sidebarHidden = Nothing,
      diffFollowsFocus = Nothing
    }

withShortcuts :: Maybe Bool -> Prefs -> Prefs
withShortcuts k p =
  Prefs
    { theme = p.theme,
      exportedOnly = p.exportedOnly,
      sidebar = p.sidebar,
      singleKeyShortcuts = k,
      changedOnly = p.changedOnly,
      diffLayout = p.diffLayout,
      sidebarHidden = p.sidebarHidden,
      diffFollowsFocus = p.diffFollowsFocus
    }

withChangedOnly :: Maybe Bool -> Prefs -> Prefs
withChangedOnly c p =
  Prefs
    { theme = p.theme,
      exportedOnly = p.exportedOnly,
      sidebar = p.sidebar,
      singleKeyShortcuts = p.singleKeyShortcuts,
      changedOnly = c,
      diffLayout = p.diffLayout,
      sidebarHidden = p.sidebarHidden,
      diffFollowsFocus = p.diffFollowsFocus
    }

withLayout :: Maybe DiffLayout -> Prefs -> Prefs
withLayout l p =
  Prefs
    { theme = p.theme,
      exportedOnly = p.exportedOnly,
      sidebar = p.sidebar,
      singleKeyShortcuts = p.singleKeyShortcuts,
      changedOnly = p.changedOnly,
      diffLayout = l,
      sidebarHidden = p.sidebarHidden,
      diffFollowsFocus = p.diffFollowsFocus
    }

hiddenEff :: Bool -> Effective -> Effective
hiddenEff h e =
  Effective
    { theme = e.theme,
      exportedOnly = e.exportedOnly,
      sidebar = e.sidebar,
      singleKeyShortcuts = e.singleKeyShortcuts,
      changedOnly = e.changedOnly,
      diffLayout = e.diffLayout,
      sidebarHidden = h,
      diffFollowsFocus = e.diffFollowsFocus
    }

withHidden :: Maybe Bool -> Prefs -> Prefs
withHidden h p =
  Prefs
    { theme = p.theme,
      exportedOnly = p.exportedOnly,
      sidebar = p.sidebar,
      singleKeyShortcuts = p.singleKeyShortcuts,
      changedOnly = p.changedOnly,
      diffLayout = p.diffLayout,
      sidebarHidden = h,
      diffFollowsFocus = p.diffFollowsFocus
    }

followsEff :: Bool -> Effective -> Effective
followsEff f e =
  Effective
    { theme = e.theme,
      exportedOnly = e.exportedOnly,
      sidebar = e.sidebar,
      singleKeyShortcuts = e.singleKeyShortcuts,
      changedOnly = e.changedOnly,
      diffLayout = e.diffLayout,
      sidebarHidden = e.sidebarHidden,
      diffFollowsFocus = f
    }

withFollows :: Maybe Bool -> Prefs -> Prefs
withFollows f p =
  Prefs
    { theme = p.theme,
      exportedOnly = p.exportedOnly,
      sidebar = p.sidebar,
      singleKeyShortcuts = p.singleKeyShortcuts,
      changedOnly = p.changedOnly,
      diffLayout = p.diffLayout,
      sidebarHidden = p.sidebarHidden,
      diffFollowsFocus = f
    }
