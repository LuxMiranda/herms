module Find.Tests (tests) where

import Data.List (isInfixOf, isPrefixOf)
import Find
import RichText (Color (..), bold, fontColor, toStr)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Types

-- | A small recipe book used by every test below. Only the directions are
-- asserted on exactly, because their rendering (@(n) step@) is simple and
-- stable; ingredient and header lines are checked with 'isInfixOf'.
tofuStirFry :: Recipe
tofuStirFry =
  Recipe
    { recipeName = "Tofu Stir Fry",
      description = "A quick weeknight dinner",
      servingSize = 2,
      ingredients =
        [ Ingredient 1 Cup "tofu" "firm",
          Ingredient 1 Cup "rice" "cooked"
        ],
      directions =
        [ "Press the tofu",
          "Fry the tofu until golden",
          "Serve over rice"
        ],
      tags = ["dinner"]
    }

seaweedPlatter :: Recipe
seaweedPlatter =
  Recipe
    { recipeName = "Seaweed Platter",
      description = "A snack",
      servingSize = 1,
      ingredients = [Ingredient 2 Cup "seaweed sheets" ""],
      directions =
        [ "Put the seaweed on the platter",
          "Add rice on the side"
        ],
      tags = []
    }

book :: [Recipe]
book = [tofuStirFry, seaweedPlatter]

tests :: TestTree
tests =
  testGroup
    "Find"
    [ testCase "match in directions" $
        findMatches ["golden"] book
          @?= ["Tofu Stir Fry: (2) Fry the tofu until golden"],
      testCase "no match returns nothing" $
        findMatches ["chocolate"] book @?= [],
      testCase "matches keep recipe order" $
        findMatches ["platter"] book
          @?= ["Seaweed Platter: (1) Put the seaweed on the platter"],
      testCase "matches across several recipes" $
        filter (" (" `isInfixOf`) (findMatches ["rice"] book)
          @?= [ "Tofu Stir Fry: (3) Serve over rice",
                "Seaweed Platter: (2) Add rice on the side"
              ],
      testCase "match in ingredients" $
        assertBool "expected an ingredient line for rice" $
          any
            (\l -> "Tofu Stir Fry: * " `isPrefixOf` l && "rice" `isInfixOf` l)
            (findMatches ["rice"] book),
      testCase "search is case sensitive" $
        findMatches ["PRESS"] book @?= [],
      testCase "regex anchors work per line" $
        findMatches ["^\\(1\\)"] book
          @?= [ "Tofu Stir Fry: (1) Press the tofu",
                "Seaweed Platter: (1) Put the seaweed on the platter"
              ],
      testCase "no patterns matches nothing" $
        findMatches [] book @?= [],
      testCase "several patterns: recipe must contain all of them" $
        -- Both recipes mention rice, but only the stir fry also has tofu.
        filter (" (" `isInfixOf`) (findMatches ["tofu", "rice"] book)
          @?= [ "Tofu Stir Fry: (1) Press the tofu",
                "Tofu Stir Fry: (2) Fry the tofu until golden",
                "Tofu Stir Fry: (3) Serve over rice"
              ],
      testCase "several patterns: they may match on different lines" $
        findMatches ["golden", "Serve"] book
          @?= [ "Tofu Stir Fry: (2) Fry the tofu until golden",
                "Tofu Stir Fry: (3) Serve over rice"
              ],
      testCase "several patterns: one missing pattern excludes the recipe" $
        findMatches ["seaweed", "tofu"] book @?= [],
      testCase "several patterns: a line is shown once even if both match" $
        findMatches ["until", "golden"] book
          @?= ["Tofu Stir Fry: (2) Fry the tofu until golden"],
      testCase "several patterns: order of patterns does not matter" $
        findMatches ["rice", "tofu"] book @?= findMatches ["tofu", "rice"] book,
      testCase "several patterns: same results as one pattern when repeated" $
        findMatches ["platter", "platter"] book @?= findMatches ["platter"] book,
      highlighting,
      testCase "recipeToString has name and numbered directions" $ do
        let s = recipeToString tofuStirFry
        assertBool "name missing" ("Tofu Stir Fry" `isInfixOf` s)
        assertBool "step missing" ("(3) Serve over rice" `isInfixOf` s),
      testCase "recipeToString has no ANSI escape codes" $
        assertBool "found an escape character" $
          '\ESC' `notElem` recipeToString tofuStirFry
    ]

-- | What 'highlightMatches' should wrap a matched part of a line in.
hl :: String -> String
hl = toStr True . bold . fontColor Red

highlighting :: TestTree
highlighting =
  testGroup
    "Highlighting"
    [ testCase "plain text of a highlighted line is unchanged" $
        toStr False (highlightMatches ["tofu"] "Fry the tofu until golden")
          @?= "Fry the tofu until golden",
      testCase "match is bold red" $
        toStr True (highlightMatches ["tofu"] "Fry the tofu")
          @?= "Fry the " ++ hl "tofu",
      testCase "every occurrence is highlighted" $
        toStr True (highlightMatches ["tofu"] "tofu and tofu")
          @?= hl "tofu" ++ " and " ++ hl "tofu",
      testCase "matches of several patterns are all highlighted" $
        toStr True (highlightMatches ["tofu", "golden"] "Fry the tofu until golden")
          @?= "Fry the " ++ hl "tofu" ++ " until " ++ hl "golden",
      testCase "overlapping matches are merged" $
        toStr True (highlightMatches ["tof", "ofu"] "tofu!")
          @?= hl "tofu" ++ "!",
      testCase "empty matches are ignored" $
        toStr True (highlightMatches ["x*"] "rice") @?= "rice",
      testCase "line with no match has no escape codes" $
        toStr True (highlightMatches ["tofu"] "Serve over rice") @?= "Serve over rice",
      testCase "result line: magenta name, highlighted match" $
        map (toStr True) (findMatchesRich ["golden"] book)
          @?= [ toStr True (fontColor Magenta "Tofu Stir Fry")
                  ++ ": (2) Fry the tofu until "
                  ++ hl "golden"
              ],
      testCase "plain results equal the rich results without colour" $
        findMatches ["tofu", "rice"] book
          @?= map (toStr False) (findMatchesRich ["tofu", "rice"] book)
    ]
