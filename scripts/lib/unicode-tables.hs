-- Generates the code-point tables of Data.Char that scripts/lib/haskell_expr.py reads.
--
-- Run it with the compiler of the backend's resolver (tdf-hq/stack.yaml) and compare its
-- "predicates", "categoryOrder" and "categories" with scripts/lib/unicode_tables.json:
--
--   ghc-9.10.3 -O1 -outputdir /tmp/unicode-tables -o /tmp/unicode-tables/tables scripts/lib/unicode-tables.hs
--   /tmp/unicode-tables/tables
--
-- The tables belong to one version of base. When the resolver changes, generate them again
-- and record the new compiler, base version and resolver in the JSON file.
import Data.Char
import Data.List (intercalate)
import Data.Version (showVersion)
import System.Info (compilerVersion)

ranges :: (Char -> Bool) -> [(Int, Int)]
ranges p = go [minBound .. maxBound]
  where
    go [] = []
    go cs = case dropWhile (not . p) cs of
      [] -> []
      rest -> let (run, more) = span p rest in (ord (head run), ord (last run)) : go more

showRanges :: [(Int, Int)] -> String
showRanges rs = "[" ++ intercalate "," ["[" ++ show a ++ "," ++ show b ++ "]" | (a, b) <- rs] ++ "]"

main :: IO ()
main = do
  let preds = [("isSpace", isSpace), ("isAlphaNum", isAlphaNum), ("isAlpha", isAlpha), ("isLetter", isLetter),
               ("isUpper", isUpper), ("isLower", isLower), ("isPunctuation", isPunctuation), ("isSymbol", isSymbol),
               ("isPrint", isPrint), ("isSeparator", isSeparator), ("isMark", isMark), ("isNumber", isNumber),
               ("isControl", isControl), ("isDigit", isDigit), ("isHexDigit", isHexDigit), ("isOctDigit", isOctDigit),
               ("isAscii", isAscii), ("isLatin1", isLatin1), ("isAsciiUpper", isAsciiUpper), ("isAsciiLower", isAsciiLower)]
      cats = [minBound .. maxBound :: GeneralCategory]
  putStrLn "{"
  putStrLn ("  \"compiler\": \"ghc-" ++ showVersion compilerVersion ++ "\",")
  putStrLn "  \"predicates\": {"
  putStrLn (intercalate ",\n" ["    \"" ++ n ++ "\": " ++ showRanges (ranges p) | (n, p) <- preds])
  putStrLn "  },"
  putStrLn ("  \"categoryOrder\": [" ++ intercalate "," [show (show c) | c <- cats] ++ "],")
  putStrLn "  \"categories\": {"
  putStrLn (intercalate ",\n" ["    \"" ++ show c ++ "\": " ++ showRanges (ranges ((== c) . generalCategory)) | c <- cats])
  putStrLn "  }"
  putStrLn "}"
