{-# LANGUAGE OverloadedStrings #-}

module TDF.Auth.AccountName
  ( accountPlaceholderName
  , isAccountPlaceholderName
  , initialAccountName
  ) where

import Data.Text (Text)
import qualified Data.Text as T

-- | The name an account carries until its owner chooses one. Clients prompt
-- for a real name while the account still shows this.
accountPlaceholderName :: Text
accountPlaceholderName = "Cuenta TDF"

isAccountPlaceholderName :: Text -> Bool
isAccountPlaceholderName name = T.strip name == accountPlaceholderName

-- A provider may supply a name; never substitute its private email when it
-- does not. Keep credential/contact data out of this default-name API.
initialAccountName :: Maybe Text -> Text
initialAccountName supplied =
  case T.strip <$> supplied of
    Just name | not (T.null name) -> name
    _ -> accountPlaceholderName
