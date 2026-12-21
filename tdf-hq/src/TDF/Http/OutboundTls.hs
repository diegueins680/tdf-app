-- | TLS settings for the shared outbound HTTPS manager.
--
-- The Haskell @tls@ library cannot verify the TLS 1.3 CertificateVerify
-- message sent by Meta's Graph API servers ("cannot verify CertificateVerify",
-- reproduced with tls 2.1.8 to 2.1.12 and crypton 1.0.1 to 1.0.6), while
-- TLS 1.2 with the same certificates and system trust store succeeds. Every
-- WhatsApp, Facebook and Instagram Graph call therefore failed. Connections to
-- Meta hosts are limited to TLS 1.2; every other host keeps the library
-- defaults, including TLS 1.3. Certificate validation is unchanged.
module TDF.Http.OutboundTls
  ( outboundTlsManagerSettings
  , requiresTls12Only
  ) where

import           Data.Char (toLower)
import           Data.List (isSuffixOf)
import           Network.Connection (TLSSettings (..))
import           Network.HTTP.Client (ManagerSettings (..))
import           Network.HTTP.Client.TLS (mkManagerSettings, tlsManagerSettings)
import qualified Network.TLS as TLS
import           Network.TLS.Extra.Cipher (ciphersuite_default)
import           Data.Default (def)

-- | Hosts whose TLS 1.3 handshake the tls library cannot complete.
tls12OnlyDomains :: [String]
tls12OnlyDomains = ["facebook.com", "instagram.com"]

-- | Whether a host is one of 'tls12OnlyDomains' or a subdomain of one.
requiresTls12Only :: String -> Bool
requiresTls12Only rawHost = any matches tls12OnlyDomains
  where
    host = map toLower (dropTrailingDot rawHost)
    matches domain = host == domain || ('.' : domain) `isSuffixOf` host
    dropTrailingDot h
      | not (null h) && last h == '.' = init h
      | otherwise = h

-- | The library's default TLS manager settings, except that connections to
-- 'requiresTls12Only' hosts negotiate TLS 1.2.
outboundTlsManagerSettings :: ManagerSettings
outboundTlsManagerSettings =
  tlsManagerSettings
    { managerTlsConnection = do
        general <- managerTlsConnection tlsManagerSettings
        tls12 <- managerTlsConnection tls12Settings
        pure $ \address host port ->
          (if requiresTls12Only host then tls12 else general) address host port
    }
  where
    tls12Settings = mkManagerSettings tls12Only Nothing
    tls12Only =
      TLSSettingsSimple
        { settingDisableCertificateValidation = False
        , settingDisableSession = False
        , settingUseServerName = False
        , settingClientSupported =
            def
              { TLS.supportedCiphers = ciphersuite_default
              , TLS.supportedVersions = [TLS.TLS12]
              }
        }
