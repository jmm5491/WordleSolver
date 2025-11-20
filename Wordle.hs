#!/usr/bin/env runhaskell
import Data.Char (isLower, isUpper, toLower)
import System.Environment (getArgs)

-- Tokenized pattern representation
data Token
  = Fixed Char -- uppercase letter → must be here
  | Floating Char -- lowercase letter → must appear somewhere else
  | Wild -- '.'
  | ForbiddenSet [Char] -- [abc] → each must appear somewhere else, but NOT here
  deriving (Show, Eq)

-- Parse a pattern string into [Token]
-- Rules:
--   '.'        -> Wild
--   'A'..'Z'   -> Fixed (lowercased)
--   'a'..'z'   -> Floating
--   '[abc]'    -> ForbiddenSet "abc"
parsePattern :: String -> [Token]
parsePattern [] = []
parsePattern ('.' : xs) = Wild : parsePattern xs
parsePattern (c : xs)
  | isUpper c = Fixed (toLower c) : parsePattern xs
  | isLower c = Floating c : parsePattern xs
  | c == '[' =
      let (inside, rest) = break (== ']') xs
       in ForbiddenSet inside : parsePattern (drop 1 rest)
  | otherwise = error $ "Bad pattern syntax near: " ++ [c]

-- matches patternTokens exclusions candidate
-- exclusions: letters that must NOT appear anywhere in the candidate
matches :: [Token] -> String -> String -> Bool
matches toks excl str
  | any (`elem` str) excl = False
  | length toks /= length str = False
  | otherwise =
      fixedPosOk
        && floatingOk
        && forbiddenSetsOk
  where
    -- 1. Uppercase → fixed-position constraints
    fixedPosOk :: Bool
    fixedPosOk =
      and
        [ str !! i == c
          | (i, Fixed c) <- zip [0 ..] toks
        ]

    -- 2. Lowercase → must appear, but NOT at that index
    floatingPos :: [(Int, Char)]
    floatingPos =
      [ (i, c)
        | (i, Floating c) <- zip [0 ..] toks
      ]

    floatingOk :: Bool
    floatingOk = all (letterRule str) floatingPos

    -- 3. [abc] → each of 'a','b','c' must appear elsewhere, and none may be here
    forbiddenSetPos :: [(Int, [Char])]
    forbiddenSetPos =
      [ (i, cs)
        | (i, ForbiddenSet cs) <- zip [0 ..] toks
      ]

    forbiddenSetsOk :: Bool
    forbiddenSetsOk =
      and
        [ str !! i `notElem` cs
            && all (`elem` otherPositions str i) cs
          | (i, cs) <- forbiddenSetPos
        ]

    -- helper: positions other than i
    otherPositions :: String -> Int -> String
    otherPositions s i =
      let (a, _ : b) = splitAt i s
       in a ++ b

    -- For a lowercase pattern letter p at index i:
    --   - str[i] must NOT be p
    --   - p must appear somewhere else in the string
    letterRule :: String -> (Int, Char) -> Bool
    letterRule s (i, p) =
      case splitAt i s of
        (before, here : after) ->
          here /= p && p `elem` (before ++ after)
        _ -> False -- lengths already checked, so this is just safety

-- Command line interface:
--   Wordle PATTERN EXCLUSIONS WORDLIST_FILE
-- where WORDLIST_FILE has one candidate per line.
main :: IO ()
main = do
  args <- getArgs
  case args of
    [pat, excl, filePath] -> do
      contents <- readFile filePath
      let toks = parsePattern pat
          candidates = filter (not . null) (lines contents)
          results = filter (matches toks excl) candidates
      mapM_ putStrLn results
    _ -> do
      putStrLn "Usage:"
      putStrLn "  Wordle PATTERN EXCLUSIONS WORDLIST"
      putStrLn ""
      putStrLn "Pattern rules:"
      putStrLn "  Uppercase letter:   must occur in this position"
      putStrLn "  lowercase letter:   must occur, but NOT in this position"
      putStrLn "  . (dot):            wildcard"
      putStrLn "  [abc]:              each of a,b,c must occur, but NOT in this position"
      putStrLn ""
      putStrLn "Exclusions:"
      putStrLn "  String of letters that must NOT appear anywhere in the candidate"
