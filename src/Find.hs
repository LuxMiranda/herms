{-# LANGUAGE OverloadedStrings #-}

module Find (findMatches, recipeToString) where

import RichText (toStr)
import Text.Regex.TDFA ((=~))
import Types

-- |
--   `findMatches` takes one or more regex strings and searches all fields of
--   the recipes for matching lines.
--
--   A recipe is only included when /every/ pattern matches somewhere in it
--   (not necessarily on the same line), so @["tofu", "rice"]@ finds recipes
--   that use both. For each included recipe, every line that matches /any/
--   of the patterns is returned, in the form
--   [Recipe name]: [matching line]
--
--   With a single pattern this behaves exactly like a plain grep. An empty
--   list of patterns matches nothing.
findMatches :: [String] -> [Recipe] -> [String]
findMatches [] = const []
findMatches rgxs = concatMap zipName
  where
    zipName r =
      let name = recipeName r
       in map (\b -> name ++ ": " ++ b) (findInRecipe rgxs r)

-- | The matching lines of one recipe, or nothing if some pattern is absent.
findInRecipe :: [String] -> Recipe -> [String]
findInRecipe rgxs r
  | all (\rgx -> any (`matches` rgx) ls) rgxs = filter (\l -> any (l `matches`) rgxs) ls
  | otherwise = []
  where
    ls = lines (recipeToString r)

-- | @line `matches` rgx@ is True when the regex matches somewhere in the line.
matches :: String -> String -> Bool
matches line rgx = line =~ rgx

-- |
--    `recipeToString` returns uncoloured output from RichText.toStr as a pure value.
--    This is the same text that would be rendered by calling `herms view`.
recipeToString :: Recipe -> String
recipeToString = toStr False . flip (showRecipe id) (Just 1)

-- had to export toStr from RichText
-- False is to remove ANSI colour codes
-- id is for the translator argument of showRecipe,
--  maybe add functionality for different language searches?
