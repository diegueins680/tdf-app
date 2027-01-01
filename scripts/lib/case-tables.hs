-- Generates the case-conversion tables of the text package that scripts/lib/haskell_expr.py reads.
--
-- Run it with the compiler of the backend's resolver (tdf-hq/stack.yaml), whose text package is
-- the one the backend is built with, and compare its output with scripts/lib/case_tables.json:
--
--   ghc-9.10.3 -O1 -package text -outputdir /tmp/case-tables -o /tmp/case-tables/tables scripts/lib/case-tables.hs
--   /tmp/case-tables/tables
--
-- T.toLower, T.toUpper and T.toCaseFold convert a text character by character, each character
-- to one, two or three characters, whatever stands beside it. A line of the output is one
-- character that does not stay as it is: its code point and the code points it becomes. The
-- surrogates U+D800 to U+DFFF are left out: no Text holds them.
--
-- The tables belong to one version of text. When the resolver changes, generate them again and
-- record the new compiler, text version and resolver in the JSON file.
{-# LANGUAGE CPP #-}
import Data.Char (chr, ord)
import Data.List (intercalate)
import qualified Data.Text as T
import Data.Version (showVersion)
import System.Info (compilerVersion)

changes :: (T.Text -> T.Text) -> [String]
changes convert =
  [ "[" ++ show code ++ "," ++ show (map ord result) ++ "]"
  | code <- [0 .. 0xD7FF] ++ [0xE000 .. 0x10FFFF]
  , let result = T.unpack (convert (T.singleton (chr code)))
  , result /= [chr code]
  ]

main :: IO ()
main = do
  putStrLn "{"
  putStrLn ("  \"compiler\": \"ghc-" ++ showVersion compilerVersion ++ "\",")
  putStrLn ("  \"text\": \"text-" ++ VERSION_text ++ "\",")
  putStrLn (intercalate ",\n"
    [ "  \"" ++ name ++ "\": [\n    " ++ intercalate ",\n    " (changes convert) ++ "\n  ]"
    | (name, convert) <- [("toLower", T.toLower), ("toUpper", T.toUpper), ("toCaseFold", T.toCaseFold)] ])
  putStrLn "}"
