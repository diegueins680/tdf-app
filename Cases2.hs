{-# LANGUAGE OverloadedStrings #-}
module Main (main) where
import Data.Char
import Data.Text (Text)
import qualified Data.Text as T

f0 :: Text -> Text
f0 raw = "id:" <> T.take 3 raw
f1 :: Text -> Text
f1 raw = "a" <> "b" <> raw <> "!"
f2 :: Text -> Text
f2 raw = if T.null raw then "none" else T.strip raw
f3 :: Text -> Text
f3 raw = T.take 4 ("ab" <> raw <> "cd")
f4 :: Text -> Text
f4 raw = T.dropWhile (== 'a') ("aa" <> raw)
f5 :: Text -> Text
f5 raw = T.strip ("  " <> raw <> " ") <> "."
f6 :: Text -> Text
f6 raw = T.dropWhileEnd (== '.') (raw <> "..") <> T.takeWhile (/= '-') raw
f7 :: Text -> Text
f7 raw = if "x" `T.isPrefixOf` raw then raw <> "1" else "y" <> raw
f8 :: Text -> Text
f8 = T.dropAround (== ' ') . T.strip
f9 :: Text -> Text
f9 = T.take 3 . T.dropWhile (== '.') . T.strip
f10 :: Text -> Text
f10 = T.strip
f11 :: Text -> Text
f11 = T.dropWhile (\c -> c == '.' || c == ' ') . T.stripEnd
f12 :: Text -> Text
f12 raw = let value = T.strip raw in if T.null value then "-" else value
main :: IO ()
main = mapM_ (print . map (map fromEnum . T.unpack)) [[f0 "\x61\&\x62\&\x63\&\x64\&\x65\&\x66\&", f0 "", f0 "\x61\&\xe9\&"], [f1 "\x78\&\x79\&", f1 ""], [f2 "", f2 "\x20\&\x71\&\x20\&", f2 "\x20\&\x20\&\x20\&"], [f3 "\x78\&", f3 "", f3 "\x77\&\x78\&\x79\&\x7a\&"], [f4 "\x61\&\x62\&\x63\&", f4 "\x61\&\x61\&\x61\&", f4 ""], [f5 "\x20\&\x6b\&\x20\&", f5 "", f5 "\x61\&\x20\&\x62\&"], [f6 "\x61\&\x2e\&\x2d\&\x62\&", f6 "\x2e\&\x2e\&", f6 "\x78\&"], [f7 "\x78\&\x61\&", f7 "\x61\&", f7 ""], [f8 "\xa0\&\x20\&\x61\&\x20\&\x62\&\x20\&\xa0\&", f8 "\x20\&\x20\&", f8 ""], [f9 "\x20\&\x2e\&\x2e\&\x61\&\x62\&\x63\&\x64\&\x20\&", f9 "\x2e\&\x2e\&\x2e\&", f9 ""], [f10 "\x20\&\x61\&\x20\&", f10 ""], [f11 "\x20\&\x2e\&\x20\&\x61\&\x2e\&\x20\&", f11 ""], [f12 "\x20\&\x20\&", f12 "\x20\&\x76\&\x20\&"]]
