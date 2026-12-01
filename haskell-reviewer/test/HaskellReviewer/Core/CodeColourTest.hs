-- | Colours for code in Haddock comments (B-3, D-373).
module HaskellReviewer.Core.CodeColourTest (tests) where

import HaskellReviewer.Core.CodeColour (colourCode)
import HaskellReviewer.Core.Project (ModuleName (..))
import HaskellReviewer.Core.RichText (Inline (..), ModLink (..), NameRef (..), RefNamespace (..))
import HaskellReviewer.Core.Tokens (DisplayClass (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "CodeColour"
    [ testCase "a code block" $
        colourCode [Str "sample x = area (Circle x)\n"]
          @?= [ Coloured VariableClass "sample",
                Str " ",
                Coloured VariableClass "x",
                Str " = ",
                Coloured VariableClass "area",
                Str " (",
                Coloured TypeConClass "Circle",
                Str " ",
                Coloured VariableClass "x",
                Str ")\n"
              ],
      testCase "inline code" $
        colourCode [Str "Int"] @?= [Coloured TypeConClass "Int"],
      testCase "a name stays a link, and counts for the lexer" $
        colourCode [Str "let y = ", Name (ref "f"), Str " 1 in y"]
          @?= [ Coloured KeywordClass "let",
                Str " ",
                Coloured VariableClass "y",
                Str " = ",
                Name (ref "f"),
                Str " ",
                Coloured LiteralClass "1",
                Str " ",
                Coloured KeywordClass "in",
                Str " ",
                Coloured VariableClass "y"
              ],
      testCase "a token cut by markup: each part keeps the colour" $
        colourCode [Str "fo", Emphasis [Str "o"], Str " 1"]
          @?= [ Coloured VariableClass "fo",
                Emphasis [Coloured VariableClass "o"],
                Str " ",
                Coloured LiteralClass "1"
              ],
      testCase "code that doesn't lex stays plain" $
        colourCode [Str "\"open"] @?= [Str "\"open"],
      testCase "a link and a module link count with their text" $
        colourCode [ModuleLink (modLink "Data.Map"), Str ".empty"]
          @?= [ModuleLink (modLink "Data.Map"), Coloured VariableClass ".empty"],
      testCase "code in code" $
        colourCode [Str "f ", Code [Str "x"]]
          @?= [Coloured VariableClass "f", Str " ", Code [Coloured VariableClass "x"]],
      testCase "nothing" $ do
        colourCode [] @?= []
        colourCode [Str ""] @?= [],
      testCase "a CR: the pieces are short, so it stays plain" $
        colourCode [Str "x\r\ny"] @?= [Str "x\r\ny"],
      testCase "a comment" $
        colourCode [Str "x -- note"]
          @?= [Coloured VariableClass "x", Str " ", Coloured CommentClass "-- note"]
    ]
  where
    modLink m = ModLink {name = ModuleName m, anchor = Nothing, label = Nothing}
    ref o = NameRef {namespace = AnyNs, qualifier = Nothing, occ = o, written = o}
