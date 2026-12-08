module Find
  ( findMatches,
    findMatchesRich,
    highlightMatches,
    recipeToString,
  )
where

import Data.List (sortOn)
import Data.String (fromString)
import RichText
import Text.Regex.TDFA (AllMatches (..), MatchLength, MatchOffset, (=~))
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
--
--   This is the plain-text version of 'findMatchesRich'.
findMatches :: [String] -> [Recipe] -> [String]
findMatches rgxs = map (toStr False) . findMatchesRich rgxs

-- |
--   Same results as 'findMatches', but formatted like @grep --color@: the
--   recipe name is magenta and every matched part of a line is bold red.
--   Print with 'putTextLn' so the colours are dropped when stdout is not a
--   terminal.
findMatchesRich :: [String] -> [Recipe] -> [RichText]
findMatchesRich [] = const []
findMatchesRich rgxs = concatMap richLines
  where
    richLines r =
      [ fontColor Magenta (recipeName r) ~~ (": " :: String) ~~ highlightMatches rgxs l
        | l <- findInRecipe rgxs r
      ]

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
--   `highlightMatches` makes every part of the line that matches any of the
--   regexes bold red. Overlapping or touching matches are merged into one
--   highlighted run, and empty matches (such as from @x*@) are ignored. The
--   plain text of the result is always the original line.
highlightMatches :: [String] -> String -> RichText
highlightMatches rgxs line = go 0 (mergeSpans spans)
  where
    spans = [sp | rgx <- rgxs, sp@(_, len) <- matchSpans line rgx, len > 0]
    go :: Int -> [(MatchOffset, MatchLength)] -> RichText
    go pos [] = fromString (drop pos line)
    go pos ((off, len) : rest) =
      slice pos off ~~ highlight (slice off (off + len)) ~~ go (off + len) rest
    slice from to = take (to - from) (drop from line)

highlight :: String -> RichText
highlight = bold . fontColor Red

-- | Offset and length of every non-overlapping match of the regex in the line.
matchSpans :: String -> String -> [(MatchOffset, MatchLength)]
matchSpans line rgx =
  getAllMatches (line =~ rgx :: AllMatches [] (MatchOffset, MatchLength))

-- | Sort spans and merge the ones that overlap or touch.
mergeSpans :: [(Int, Int)] -> [(Int, Int)]
mergeSpans = go . sortOn fst
  where
    go ((o1, l1) : (o2, l2) : rest)
      | o2 <= o1 + l1 = go ((o1, max (o1 + l1) (o2 + l2) - o1) : rest)
      | otherwise = (o1, l1) : go ((o2, l2) : rest)
    go spans = spans

-- |
--    `recipeToString` returns uncoloured output from RichText.toStr as a pure value.
--    This is the same text that would be rendered by calling `herms view`.
recipeToString :: Recipe -> String
recipeToString = toStr False . flip (showRecipe id) (Just 1)

-- False is to remove ANSI colour codes
-- id is for the translator argument of showRecipe,
--  maybe add functionality for different language searches?
