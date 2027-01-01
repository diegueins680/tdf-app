{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module TDF.ServerRadio
  ( radioServer
  , radioFacetsQuery
  , StreamMetadata(..)
  , validateRadioStreamUrl
  , validateRadioTransmissionPublicBase
  , validateRadioTransmissionIngestBase
  , validateRadioTransmissionWhipBase
  , nativeBroadcastUnavailable
  , isLegacyBroadcastUrl
  , validateRadioOptionalMetadataField
  , validateRadioCountryMutation
  , validateRadioGenreMutation
  , validateRadioFetchedMetadata
  , validateRadioSearchFilter
  , validateRadioImportSources
  , validateRadioImportLimit
  , validateRadioMetadataRefreshLimit
  , radioMetadataRefreshCandidates
  , radioMetadataRefreshBudgetSeconds
  , fetchRadioStreamMetadata
  , resolveRadioNowPlayingFetchResult
  , parseIcyMetaIntHeader
  , validateRadioCatalogAccess
  , hardenRadioFetchRequest
  ) where

import           Control.Applicative    ((<|>))
import           TDF.App.FailureBoundary (fixedFailure)
import           Control.Monad          (forM, forM_, when)
import           Control.Monad.Except   (MonadError)
import           Control.Monad.IO.Class (MonadIO, liftIO)
import           Control.Monad.Reader   (MonadReader, ask)
import           Data.Char              (GeneralCategory(Format, LineSeparator, ParagraphSeparator),
                                         digitToInt, generalCategory, isAlphaNum, isAscii, isControl, isDigit,
                                         isHexDigit, isSpace)
import           Data.Int               (Int64)
import           Data.List              (find, findIndex, sortOn)
import qualified Data.Map.Strict        as Map
import           Data.Maybe             (catMaybes, fromMaybe, isJust, isNothing)
import qualified Data.ByteString        as BS
import qualified Data.ByteString.Char8  as BS8
import qualified Data.CaseInsensitive   as CI
import           Data.Text              (Text)
import qualified Data.Text              as T
import qualified Data.Text.Encoding     as TE
import           Data.Text.Encoding.Error (lenientDecode)
import           Data.Time              (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)
import           System.Timeout         (timeout)
import           Text.Read              (readMaybe)
import qualified Data.ByteString.Lazy   as BL
import           Database.Persist       (Entity(..), PersistValue(PersistText), (=.), (==.), (+=.), (<-.),
                                         SelectOpt(Asc), deleteBy, getBy, insert, repsert,
                                         get, selectFirst, selectList, update, updateWhere)
import           Database.Persist.Sql   (Single(..), SqlPersistT, fromSqlKey, rawSql, runSqlPool, toSqlKey)
import           Servant                (NoContent(..), ServerError, ServerT, err400, err403, err500, err502, err503, errBody, throwError, (:<|>)(..))
import           Network.HTTP.Client    (BodyReader, Manager, brRead, httpLbs, parseRequest, responseBody,
                                         responseHeaders, responseTimeoutMicro, requestHeaders, withResponse, Request(..))
import           Network.HTTP.Types.URI (urlDecode)
import           Data.UUID              (UUID)
import qualified Data.Aeson             as Aeson
import           Data.Aeson             (Value)
import qualified TDF.CMS.Models         as CMS
import           TDF.Taxonomy.Filter    (TaxonomyFilter, mkTaxonomyFilter, taxonomyInputColumnsSql, taxonomyInputParams)
import qualified Data.UUID              as UUID

import           TDF.API.Radio          (RadioAPI)
import           TDF.API.Types          (RadioAutoStopOptionDTO(..), RadioAutoStopOptionsDTO(..), RadioStreamDTO(..), RadioStreamUpsert(..), RadioPresenceDTO(..),
                                         RadioPresenceUpsert(..), RadioImportRequest(..), RadioImportResult(..),
                                         RadioMetadataRefreshRequest(..), RadioMetadataRefreshResult(..),
                                         RadioNowPlayingRequest(..), RadioNowPlayingResult(..),
                                         RadioTransmissionRequest(..), RadioTransmissionInfo(..))
import           TDF.Auth               (AuthedUser(..), ModuleAccess, hasModuleAccess)
import qualified TDF.Catalog.Models     as Catalog
import           TDF.DB                 (Env(..), sharedTlsManager)
import           TDF.Models
import           TDF.Profiles.Artist    (resolvePublishedGenreSelections)

data StreamMetadata = StreamMetadata
  { smName  :: Maybe Text
  , smGenre :: Maybe Text
  } deriving (Show, Eq)

data RadioImportCandidate = RadioImportCandidate
  { ricStreamUrl     :: Text
  , ricName          :: Maybe Text
  , ricObservedCountry :: Maybe Text
  , ricObservedGenre :: Maybe Text
  } deriving (Show, Eq)

data ObservedCountryResolution = ObservedCountryResolution
  { ocrOriginalValue   :: Text
  , ocrNormalizedValue :: Text
  , ocrCandidateIds    :: [UUID]
  , ocrCountryId       :: Maybe UUID
  , ocrStatus          :: Text
  } deriving (Show, Eq)

data ObservedGenreResolution = ObservedGenreResolution
  { ogrOriginalValue   :: Text
  , ogrNormalizedValue :: Text
  , ogrCandidateIds    :: [UUID]
  , ogrGenreId         :: Maybe UUID
  , ogrStatus          :: Text
  } deriving (Show, Eq)

lookupHeader :: BS.ByteString -> [(CI.CI BS.ByteString, BS.ByteString)] -> Maybe BS.ByteString
lookupHeader key hdrs =
  let target = CI.mk key
  in fmap snd (find (\(k, _) -> k == target) hdrs)

parseIcyMetaIntHeader :: BS.ByteString -> Maybe Int
parseIcyMetaIntHeader rawHeader = do
  let header = trimHeaderValue rawHeader
  if BS.null header || not (BS8.all isDigit header) || hasLeadingZero header
    then Nothing
    else case readMaybe (BS8.unpack header) of
      Just value | value > 0 && value <= maxIcyMetaIntBytes -> Just value
      _                      -> Nothing
  where
    hasLeadingZero header =
      BS.length header > 1 && BS8.head header == '0'

maxIcyMetaIntBytes :: Int
maxIcyMetaIntBytes = 262144

trimHeaderValue :: BS.ByteString -> BS.ByteString
trimHeaderValue =
  BS8.dropWhile isSpace
    . BS8.reverse
    . BS8.dropWhile isSpace
    . BS8.reverse

validateRadioStreamUrl :: Text -> Either ServerError Text
validateRadioStreamUrl rawUrl
  | T.null streamUrl =
      Left err400 { errBody = "streamUrl is required" }
  | T.length streamUrl > maxRadioStreamUrlChars =
      Left err400 { errBody = "streamUrl must be 2048 characters or fewer" }
  | T.any isSpace streamUrl =
      Left err400 { errBody = "streamUrl must not contain whitespace" }
  | T.any isControl streamUrl =
      Left err400 { errBody = "streamUrl must not contain control characters" }
  | T.any isHiddenRadioFormatChar streamUrl =
      Left err400 { errBody = "streamUrl must not contain hidden formatting characters" }
  | Nothing <- mRemainder =
      Left err400 { errBody = "streamUrl must be http(s)" }
  | "#" `T.isInfixOf` streamUrl =
      Left err400 { errBody = "streamUrl must not include a fragment" }
  | T.null authority =
      Left err400 { errBody = "streamUrl must include a host" }
  | Left authorityErr <- validateRadioAuthority authority =
      Left authorityErr
  | T.any (not . isAscii) streamUrl =
      Left err400 { errBody = "streamUrl must contain only ASCII URL characters" }
  | hasAmbiguousRadioBasePath streamUrl =
      Left err400
        { errBody =
            "streamUrl path must not contain empty, dot, or dot-dot segments"
        }
  | otherwise =
      Right streamUrl
  where
    streamUrl = T.strip rawUrl
    lowerUrl = T.toLower streamUrl
    mRemainder
      | "http://" `T.isPrefixOf` lowerUrl = Just (T.drop 7 streamUrl)
      | "https://" `T.isPrefixOf` lowerUrl = Just (T.drop 8 streamUrl)
      | otherwise = Nothing
    authority =
      maybe "" (T.takeWhile (\c -> c /= '/' && c /= '?' && c /= '#')) mRemainder

maxRadioStreamUrlChars :: Int
maxRadioStreamUrlChars = 2048

validateRadioTransmissionPublicBase :: Text -> Either ServerError Text
validateRadioTransmissionPublicBase rawBase =
  case validateRadioStreamUrl rawBase of
    Left err -> Left (radioFieldError "RADIO_PUBLIC_BASE" err)
    Right publicBase ->
      let normalizedPublicBase = normalizePublicBaseScheme publicBase
      in if not ("https://" `T.isPrefixOf` normalizedPublicBase)
           then Left err400 { errBody = "RADIO_PUBLIC_BASE must be https" }
           else if T.any (`elem` ("?#" :: String)) normalizedPublicBase
             then Left err400 { errBody = "RADIO_PUBLIC_BASE must not include query or fragment" }
           else if hasAmbiguousRadioBasePath normalizedPublicBase
             then Left err400 { errBody = "RADIO_PUBLIC_BASE path must not contain empty, dot, or dot-dot segments" }
             else Right (T.dropWhileEnd (== '/') normalizedPublicBase)

validateRadioTransmissionIngestBase :: Text -> Either ServerError Text
validateRadioTransmissionIngestBase =
  validateRadioTransmissionEndpointBase "RADIO_INGEST_BASE" "rtmp(s)" ["rtmp", "rtmps"]

validateRadioTransmissionWhipBase :: Text -> Either ServerError Text
validateRadioTransmissionWhipBase =
  validateRadioTransmissionEndpointBase "RADIO_WHIP_BASE" "https" ["https"]

-- No deployed/provider contract currently separates playback identity from
-- publisher authority. Configuration alone cannot establish that boundary.
nativeBroadcastUnavailable :: ServerError
nativeBroadcastUnavailable = err503
  { errBody = "Native broadcasting is unavailable pending verified publisher authorization" }

-- Historical native creation published the UUID stream key as a URL path.
-- With no provenance column, conservatively quarantine that shape. This can
-- also withhold public UUID-addressed stations; it is not a privacy classifier.
isLegacyBroadcastUrl :: Text -> Bool
isLegacyBroadcastUrl url =
  let rawPath = T.intercalate "/" . drop 3 . T.splitOn "/" $
        T.takeWhile (\c -> c /= '?' && c /= '#') url
      decoded = TE.decodeUtf8With lenientDecode (urlDecode False (TE.encodeUtf8 rawPath))
  in T.any (== '%') decoded || any (isJust . UUID.fromText) (T.splitOn "/" decoded)

validateRadioOptionalMetadataField
  :: Text
  -> Int
  -> Maybe Text
  -> Either ServerError (Maybe Text)
validateRadioOptionalMetadataField _ _ Nothing = Right Nothing
validateRadioOptionalMetadataField fieldName maxLength (Just rawValue) =
  let value = T.strip rawValue
  in if T.null value
       then Right Nothing
       else if T.length value > maxLength
         then Left err400
           { errBody =
               BL.fromStrict . TE.encodeUtf8 $
                 fieldName <> " must be " <> T.pack (show maxLength) <> " characters or fewer"
           }
         else if T.any isUnsafeRadioTextChar value
           then Left err400
             { errBody =
                 BL.fromStrict . TE.encodeUtf8 $
                   fieldName <> " must not contain control or hidden formatting characters"
           }
         else Right (Just value)

validateRadioGenreMutation :: Maybe UUID -> Maybe Bool -> Either ServerError ()
validateRadioGenreMutation genreId clearGenre
  | fromMaybe False clearGenre && isJust genreId =
      Left err400 { errBody = "rsuClearGenre cannot be combined with rsuGenreId" }
  | otherwise = Right ()

validateRadioCountryMutation :: Maybe UUID -> Maybe Bool -> Either ServerError ()
validateRadioCountryMutation countryId clearCountry
  | fromMaybe False clearCountry && isJust countryId =
      Left err400 { errBody = "rsuClearCountry cannot be combined with rsuCountryId" }
  | otherwise = Right ()

validateRadioFetchedMetadata :: StreamMetadata -> Either Text StreamMetadata
validateRadioFetchedMetadata StreamMetadata{..} = do
  name <- validateRadioFetchedMetadataField "icy-name" 160 smName
  genre <- validateRadioFetchedMetadataField "icy-genre" 120 smGenre
  if isNothing name && isNothing genre
    then Left "no metadata"
    else Right StreamMetadata { smName = name, smGenre = genre }

validateRadioFetchedMetadataField :: Text -> Int -> Maybe Text -> Either Text (Maybe Text)
validateRadioFetchedMetadataField _ _ Nothing = Right Nothing
validateRadioFetchedMetadataField fieldName maxLength (Just rawValue)
  | T.null value =
      Right Nothing
  | T.length value > maxLength =
      Left (fieldName <> " metadata must be " <> T.pack (show maxLength) <> " characters or fewer")
  | T.any isUnsafeRadioTextChar value =
      Left (fieldName <> " metadata must not contain control or hidden formatting characters")
  | otherwise =
      Right (Just value)
  where
    value = T.strip rawValue

validateRadioSearchFilter :: Text -> Int -> Maybe Text -> Either ServerError (Maybe Text)
validateRadioSearchFilter _ _ Nothing = Right Nothing
validateRadioSearchFilter fieldName maxLength (Just rawValue)
  | T.null value =
      Left err400
        { errBody = BL.fromStrict . TE.encodeUtf8 $
            fieldName <> " filter must be omitted or non-blank"
        }
  | T.length value > maxLength =
      Left err400
        { errBody = BL.fromStrict . TE.encodeUtf8 $
            fieldName <> " filter must be " <> T.pack (show maxLength) <> " characters or fewer"
        }
  | T.any isUnsafeRadioTextChar value =
      Left err400
        { errBody = BL.fromStrict . TE.encodeUtf8 $
            fieldName <> " filter must not contain control or hidden formatting characters"
        }
  | otherwise =
      Right (Just (T.toLower value))
  where
    value = T.strip rawValue

radioCatalogValidationError :: Text -> ServerError
radioCatalogValidationError message =
  err400 { errBody = BL.fromStrict (TE.encodeUtf8 message) }

isUnsafeRadioTextChar :: Char -> Bool
isUnsafeRadioTextChar ch =
  isControl ch || isHiddenRadioFormatChar ch

isHiddenRadioFormatChar :: Char -> Bool
isHiddenRadioFormatChar ch =
  generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]

validateRadioTransmissionEndpointBase :: Text -> Text -> [Text] -> Text -> Either ServerError Text
validateRadioTransmissionEndpointBase label allowedSchemesText allowedSchemes rawBase
  | T.null endpointBase =
      Left err400 { errBody = fieldBody " is required" }
  | T.any isSpace endpointBase =
      Left err400 { errBody = fieldBody " must not contain whitespace" }
  | T.any isControl endpointBase =
      Left err400 { errBody = fieldBody " must not contain control characters" }
  | T.any isHiddenRadioFormatChar endpointBase =
      Left err400 { errBody = fieldBody " must not contain hidden formatting characters" }
  | Nothing <- mRemainder =
      Left err400 { errBody = fieldBody (" must be " <> allowedSchemesText) }
  | T.null authority =
      Left err400 { errBody = fieldBody " must include a host" }
  | Left authorityErr <- validateRadioAuthority authority =
      Left (radioFieldError label authorityErr)
  | T.any (not . isAscii) endpointBase =
      Left err400 { errBody = fieldBody " must contain only ASCII URL characters" }
  | T.any (`elem` ("?#" :: String)) normalizedEndpointBase =
      Left err400 { errBody = fieldBody " must not include query or fragment" }
  | hasAmbiguousRadioBasePath normalizedEndpointBase =
      Left err400 { errBody = fieldBody " path must not contain empty, dot, or dot-dot segments" }
  | otherwise =
      Right (T.dropWhileEnd (== '/') normalizedEndpointBase)
  where
    endpointBase = T.strip rawBase
    lowerEndpointBase = T.toLower endpointBase
    matchingScheme =
      find
        (\scheme -> (scheme <> "://") `T.isPrefixOf` lowerEndpointBase)
        allowedSchemes
    mRemainder =
      fmap
        (\scheme -> T.drop (T.length scheme + 3) endpointBase)
        matchingScheme
    normalizedEndpointBase =
      case matchingScheme of
        Nothing -> endpointBase
        Just scheme -> scheme <> "://" <> T.drop (T.length scheme + 3) endpointBase
    authority =
      maybe "" (T.takeWhile (\c -> c /= '/' && c /= '?' && c /= '#')) mRemainder
    fieldBody suffix =
      BL.fromStrict (TE.encodeUtf8 (label <> suffix))

hasAmbiguousRadioBasePath :: Text -> Bool
hasAmbiguousRadioBasePath rawUrl =
  any isAmbiguousPathSegment pathSegments
  where
    lowerUrl = T.toLower rawUrl
    noScheme
      | "https://" `T.isPrefixOf` lowerUrl = T.drop 8 rawUrl
      | "http://" `T.isPrefixOf` lowerUrl = T.drop 7 rawUrl
      | "rtmps://" `T.isPrefixOf` lowerUrl = T.drop 8 rawUrl
      | "rtmp://" `T.isPrefixOf` lowerUrl = T.drop 7 rawUrl
      | otherwise = rawUrl
    authorityAndPath = T.takeWhile (\ch -> ch /= '?' && ch /= '#') noScheme
    path = T.dropWhile (/= '/') authorityAndPath
    trimmedPath = T.dropWhileEnd (== '/') path
    pathSegments =
      if T.null trimmedPath
        then []
        else T.splitOn "/" (T.drop 1 trimmedPath)
    isAmbiguousPathSegment segment =
      segment == "" || decodedSegment == "." || decodedSegment == ".."
      where
        decodedSegment = decodeUrlEncodedRadioDots (T.toLower segment)

decodeUrlEncodedRadioDots :: Text -> Text
decodeUrlEncodedRadioDots txt =
  case T.uncons txt of
    Nothing ->
      ""
    Just ('%', rest)
      | "2e" `T.isPrefixOf` rest ->
          "." <> decodeUrlEncodedRadioDots (T.drop 2 rest)
      | otherwise ->
          "%" <> decodeUrlEncodedRadioDots rest
    Just (ch, rest) ->
      T.singleton ch <> decodeUrlEncodedRadioDots rest

radioFieldError :: Text -> ServerError -> ServerError
radioFieldError label err =
  let bodyText =
        TE.decodeUtf8With lenientDecode (BL.toStrict (errBody err))
  in err
      { errBody =
          BL.fromStrict
            (TE.encodeUtf8 (T.replace "streamUrl" label bodyText))
      }

normalizePublicBaseScheme :: Text -> Text
normalizePublicBaseScheme baseUrl
  | "https://" `T.isPrefixOf` lowerUrl = "https://" <> T.drop 8 baseUrl
  | "http://" `T.isPrefixOf` lowerUrl = "http://" <> T.drop 7 baseUrl
  | otherwise = baseUrl
  where
    lowerUrl = T.toLower baseUrl

validateRadioImportSources :: Maybe [Text] -> Either ServerError [Text]
validateRadioImportSources Nothing = Right defaultRadioImportSources
validateRadioImportSources (Just rawSources)
  | any (T.null . T.strip) rawSources =
      Left err400 { errBody = "sources must not include blank entries" }
  | otherwise =
      case dedupeCanonicalSources cleanedSources of
        [] ->
          Left err400 { errBody = "sources must include at least one public http(s) URL" }
        sources
          | length sources > maxRadioImportSources ->
              Left err400 { errBody = "sources must include at most 8 public http(s) URLs" }
          | otherwise ->
              traverse validateExplicitSource sources
  where
    validateExplicitSource source =
      case validateRadioStreamUrl source of
        Left err -> Left (toRadioImportSourceError err)
        Right validSource -> Right validSource

    toRadioImportSourceError err =
      let bodyText =
            TE.decodeUtf8With lenientDecode (BL.toStrict (errBody err))
      in err
          { errBody =
              BL.fromStrict
                (TE.encodeUtf8 (T.replace "streamUrl" "source" bodyText))
          }

    cleanedSources =
      map (T.strip . canonicalRadioImportSource) rawSources

    dedupeCanonicalSources =
      reverse
        . fst
        . foldl'
            (\(uniqueSources, seen) source ->
               let sourceKey = T.toLower source
               in if Map.member sourceKey seen
                    then (uniqueSources, seen)
                    else (source : uniqueSources, Map.insert sourceKey () seen))
            ([], Map.empty)

maxRadioImportSources :: Int
maxRadioImportSources = 8

defaultRadioImportSources :: [Text]
defaultRadioImportSources =
  [ "https://raw.githubusercontent.com/mikepierce/internet-radio-streams/master/streams.csv"
  , "https://www.rcast.net/dir"
  , "https://www.internet-radio.com"
  , "https://raw.githubusercontent.com/junguler/m3u-radio-music-playlists/master/all.m3u"
  ]

canonicalRadioImportSource :: Text -> Text
canonicalRadioImportSource src
  | Just path <- githubComPath source
  , githubRepoPath "mikepierce/internet-radio-streams" path =
      "https://raw.githubusercontent.com/mikepierce/internet-radio-streams/master/streams.csv"
  | Just path <- githubComPath source
  , githubRepoPath "junguler/m3u-radio-music-playlists" path =
      "https://raw.githubusercontent.com/junguler/m3u-radio-music-playlists/master/all.m3u"
  | T.isSuffixOf ".csv" source = source
  | otherwise = source
  where
    source = T.strip src
    githubComPath raw =
      T.stripPrefix "https://github.com/" lowerRaw
        <|> T.stripPrefix "http://github.com/" lowerRaw
      where
        lowerRaw = T.toLower raw
    githubRepoPath repo path =
      path == repo || (repo <> "/") `T.isPrefixOf` path

validateRadioAuthority :: Text -> Either ServerError ()
validateRadioAuthority rawAuthority
  | T.any (== '@') rawAuthority =
      Left err400 { errBody = "streamUrl must not include user info" }
  | "[" `T.isPrefixOf` rawAuthority =
      validateBracketedAuthority rawAuthority
  | T.count ":" rawAuthority > 1 =
      Left err400 { errBody = "streamUrl must include a valid host" }
  | otherwise =
      let (host, portSuffix) = T.breakOn ":" rawAuthority
      in do
        validateAuthorityHost host
        validatePortSuffix portSuffix
  where
    validateBracketedAuthority authority = do
      let (hostPart, rest) = T.breakOn "]" authority
          host = T.drop 1 hostPart
      if T.null rest
        then Left err400 { errBody = "streamUrl must include a valid host" }
        else do
          validateBracketedHost host
          validatePortSuffix (T.drop 1 rest)

    validateBracketedHost host
      | T.null host = Left err400 { errBody = "streamUrl must include a host" }
      | not (isValidBracketedIpv6Host host) =
          Left err400 { errBody = "streamUrl must include a valid host" }
      | otherwise = validatePublicRadioHost host

    validateAuthorityHost host
      | T.null host = Left err400 { errBody = "streamUrl must include a host" }
      | T.length host > maxRadioHostnameChars =
          Left err400 { errBody = "streamUrl must include a valid host" }
      | T.isPrefixOf "." host || T.isSuffixOf "." host =
          Left err400 { errBody = "streamUrl must include a valid host" }
      | isAmbiguousNumericHost host =
          Left err400 { errBody = "streamUrl must include a valid host" }
      | any invalidHostLabel (T.splitOn "." host) =
          Left err400 { errBody = "streamUrl must include a valid host" }
      | otherwise = validatePublicRadioHost host
      where
        invalidHostLabel label =
          T.null label
            || T.length label > maxRadioHostnameLabelChars
            || T.isPrefixOf "-" label
            || T.isSuffixOf "-" label
            || T.any (not . isValidHostChar) label

        isValidHostChar c = isAscii c && (isAlphaNum c || c == '-')

    validatePortSuffix suffix
      | T.null suffix = Right ()
      | ":" `T.isPrefixOf` suffix =
          let port = T.drop 1 suffix
          in if T.null port || T.any (not . isDigit) port
               then Left err400 { errBody = "streamUrl port must be numeric" }
               else if T.length port > 1 && T.head port == '0'
                 then Left err400 { errBody = "streamUrl port must not include leading zeros" }
               else case readMaybe (T.unpack port) :: Maybe Int of
                 Just portNumber | portNumber >= 1 && portNumber <= 65535 ->
                   Right ()
                 _ ->
                   Left err400 { errBody = "streamUrl port must be between 1 and 65535" }
      | otherwise =
          Left err400 { errBody = "streamUrl must include a valid host" }

maxRadioHostnameChars :: Int
maxRadioHostnameChars = 253

maxRadioHostnameLabelChars :: Int
maxRadioHostnameLabelChars = 63

isValidBracketedIpv6Host :: Text -> Bool
isValidBracketedIpv6Host host =
  T.any (== ':') host
    && T.all isValidBracketedHostChar host
    && case T.splitOn "::" host of
      [single] ->
        ipv6SegmentCount (T.splitOn ":" single) == Just 8
      [leftSide, rightSide] ->
        let mSegmentCount =
              (+) <$> ipv6SegmentCount (compressedSideSegments leftSide)
                  <*> ipv6SegmentCount (compressedSideSegments rightSide)
        in isValidCompressedSide leftSide
            && isValidCompressedSide rightSide
            && maybe False (< 8) mSegmentCount
      _ -> False
  where
    isValidBracketedHostChar c =
      isAscii c && (isHexDigit c || c == ':' || c == '.')

    compressedSideSegments txt =
      if T.null txt then [] else T.splitOn ":" txt

    isValidCompressedSide txt =
      T.null txt || all (not . T.null) (T.splitOn ":" txt)

ipv6SegmentCount :: [Text] -> Maybe Int
ipv6SegmentCount segments =
  case break (T.any (== '.')) segments of
    (hextets, []) ->
      if all isValidIpv6Hextet hextets
        then Just (length hextets)
        else Nothing
    (hextets, [ipv4])
      | all isValidIpv6Hextet hextets ->
          case parseIpv4Octets ipv4 of
            Just _  -> Just (length hextets + 2)
            Nothing -> Nothing
    _ -> Nothing
  where
    isValidIpv6Hextet segment =
      not (T.null segment)
        && T.length segment <= 4
        && T.all isHexDigit segment

validatePublicRadioHost :: Text -> Either ServerError ()
validatePublicRadioHost rawHost
  | normalized == "localhost" || ".localhost" `T.isSuffixOf` normalized =
      Left nonPublicRadioHostError
  | Just octets <- parseIpv4Octets normalized
  , isNonPublicIpv4 octets =
      Left nonPublicRadioHostError
  | hasAmbiguousTrailingIpv4 normalized =
      Left err400 { errBody = "streamUrl must include a valid host" }
  | Just octets <- trailingIpv4Octets normalized
  , isNonPublicIpv4 octets =
      Left nonPublicRadioHostError
  | isNonPublicIpv6 normalized =
      Left nonPublicRadioHostError
  | requiresExplicitPublicHostname normalized =
      Left err400 { errBody = "streamUrl host must be a public hostname or IP address" }
  | otherwise =
      Right ()
  where
    normalized = T.toLower rawHost
    nonPublicRadioHostError =
      err400
        { errBody =
            "streamUrl must not target localhost or private network addresses, including reserved ranges"
        }

    requiresExplicitPublicHostname host =
      not (T.any (== '.') host)
        && not (T.any (== ':') host)
        && isNothing (parseIpv4Octets host)

hasAmbiguousTrailingIpv4 :: Text -> Bool
hasAmbiguousTrailingIpv4 host =
  let suffix = T.takeWhileEnd (/= ':') host
  in T.any (== '.') suffix
      && T.all (\c -> isDigit c || c == '.') suffix
      && isNothing (parseIpv4Octets suffix)

parseIpv4Octets :: Text -> Maybe (Int, Int, Int, Int)
parseIpv4Octets host =
  case T.splitOn "." host of
    [a, b, c, d] -> do
      oa <- parseOctet a
      ob <- parseOctet b
      oc <- parseOctet c
      od <- parseOctet d
      pure (oa, ob, oc, od)
    _ -> Nothing
  where
    parseOctet octet
      | T.null octet || T.any (not . isDigit) octet = Nothing
      | T.length octet > 1 && T.head octet == '0' = Nothing
      | otherwise = do
          value <- readMaybe (T.unpack octet)
          if value >= 0 && value <= 255
            then Just value
            else Nothing

isAmbiguousNumericHost :: Text -> Bool
isAmbiguousNumericHost host =
  T.all (\c -> isDigit c || c == '.') host
    && isNothing (parseIpv4Octets host)

trailingIpv4Octets :: Text -> Maybe (Int, Int, Int, Int)
trailingIpv4Octets host =
  let suffix = T.takeWhileEnd (/= ':') host
  in if T.any (== '.') suffix
       then parseIpv4Octets suffix
       else Nothing

isNonPublicIpv4 :: (Int, Int, Int, Int) -> Bool
isNonPublicIpv4 (a, b, c, _) =
  a == 0
    || a == 10
    || a == 127
    || (a == 100 && b >= 64 && b <= 127)
    || (a == 169 && b == 254)
    || (a == 172 && b >= 16 && b <= 31)
    || (a == 192 && b == 0 && c == 0)
    || (a == 192 && b == 0 && c == 2)
    || (a == 192 && b == 168)
    || (a == 198 && (b == 18 || b == 19))
    || (a == 198 && b == 51 && c == 100)
    || (a == 203 && b == 0 && c == 113)
    || (a >= 224 && a <= 255)

isNonPublicIpv6 :: Text -> Bool
isNonPublicIpv6 host =
  host == "::"
    || host == "::1"
    || isDocumentation firstSegment secondSegment
    || isMulticast firstSegment
    || isUniqueLocal firstSegment
    || isLinkLocal firstSegment
    || isSiteLocal firstSegment
    || maybe False isNonPublicIpv4 (sixToFourIpv4Octets host)
    || maybe False isNonPublicIpv4 (nat64Ipv4Octets host)
    || maybe False isNonPublicIpv4 (embeddedIpv4Octets host)
  where
    segments = T.splitOn ":" host
    firstSegment = headOrEmpty segments
    secondSegment =
      case drop 1 segments of
        segment:_ -> segment
        [] -> ""

    headOrEmpty [] = ""
    headOrEmpty (segment:_) = segment

    isDocumentation first second =
      first == "2001" && second `elem` ["db8", "0db8"]

    isMulticast segment =
      "ff" `T.isPrefixOf` segment

    isUniqueLocal segment =
      "fc" `T.isPrefixOf` segment || "fd" `T.isPrefixOf` segment

    isLinkLocal segment =
      any (`T.isPrefixOf` segment) ["fe8", "fe9", "fea", "feb"]

    isSiteLocal segment =
      any (`T.isPrefixOf` segment) ["fec", "fed", "fee", "fef"]

sixToFourIpv4Octets :: Text -> Maybe (Int, Int, Int, Int)
sixToFourIpv4Octets host =
  case parseIpv6Hextets host of
    Just (prefix:hi:lo:_)
      | prefix == 0x2002 ->
          Just (hi `div` 256, hi `mod` 256, lo `div` 256, lo `mod` 256)
    _ -> Nothing

nat64Ipv4Octets :: Text -> Maybe (Int, Int, Int, Int)
nat64Ipv4Octets host =
  case parseIpv6Hextets host of
    Just [0x0064, 0xff9b, 0, 0, 0, 0, hi, lo] ->
      Just (hi `div` 256, hi `mod` 256, lo `div` 256, lo `mod` 256)
    _ -> Nothing

embeddedIpv4Octets :: Text -> Maybe (Int, Int, Int, Int)
embeddedIpv4Octets host =
  case parseIpv6Hextets host of
    Just [0, 0, 0, 0, 0, marker, hi, lo]
      | marker == 0 || marker == 0xffff ->
          Just (hi `div` 256, hi `mod` 256, lo `div` 256, lo `mod` 256)
    _ -> Nothing

parseIpv6Hextets :: Text -> Maybe [Int]
parseIpv6Hextets host =
  case T.splitOn "::" host of
    [single] -> do
      hextets <- parseIpv6Side (T.splitOn ":" single)
      if length hextets == 8 then Just hextets else Nothing
    [leftSide, rightSide] -> do
      leftHextets <- parseIpv6Side (sideSegments leftSide)
      rightHextets <- parseIpv6Side (sideSegments rightSide)
      let zeroCount = 8 - length leftHextets - length rightHextets
      if zeroCount <= 0
        then Nothing
        else Just (leftHextets <> replicate zeroCount 0 <> rightHextets)
    _ -> Nothing
  where
    sideSegments txt =
      if T.null txt then [] else T.splitOn ":" txt

parseIpv6Side :: [Text] -> Maybe [Int]
parseIpv6Side segments =
  case break (T.any (== '.')) segments of
    (hextets, []) ->
      traverse parseIpv6Hextet hextets
    (hextets, [ipv4]) -> do
      parsedHextets <- traverse parseIpv6Hextet hextets
      (a, b, c, d) <- parseIpv4Octets ipv4
      pure (parsedHextets <> [a * 256 + b, c * 256 + d])
    _ -> Nothing

parseIpv6Hextet :: Text -> Maybe Int
parseIpv6Hextet segment
  | T.null segment = Nothing
  | T.length segment > 4 = Nothing
  | T.any (not . isHexDigit) segment = Nothing
  | otherwise =
      Just (T.foldl' (\acc ch -> acc * 16 + digitToInt ch) 0 segment)

validateRadioImportLimit :: Maybe Int -> Either ServerError Int
validateRadioImportLimit = validateRadioBatchLimit 800

validateRadioMetadataRefreshLimit :: Maybe Int -> Either ServerError Int
validateRadioMetadataRefreshLimit = validateRadioBatchLimit 400

validateRadioBatchLimit :: Int -> Maybe Int -> Either ServerError Int
validateRadioBatchLimit defaultLimit Nothing = Right defaultLimit
validateRadioBatchLimit defaultLimit (Just rawLimit)
  | rawLimit < 1 || rawLimit > defaultLimit =
      Left err400 { errBody = "limit must be between 1 and " <> BL.fromStrict (BS8.pack (show defaultLimit)) }
  | otherwise =
      Right rawLimit

-- | The streams one refresh request works through, least recently checked
-- first (never checked before any other). Every attempt stamps the stream, so
-- repeated requests move through the whole catalog instead of retrying the
-- same unreachable or unclassifiable streams.
radioMetadataRefreshCandidates :: Bool -> Int -> [Entity RadioStream] -> [Entity RadioStream]
radioMetadataRefreshCandidates onlyMissing cap =
  take cap . sortOn checkedOrder . filter wanted
  where
    checkedOrder (Entity streamId stream) = (radioStreamLastCheckedAt stream, streamId)
    wanted (Entity _ stream) =
      not onlyMissing || isNothing (radioStreamName stream) || isNothing (radioStreamGenreId stream)

-- | One refresh request starts no further fetch after this long, so it ends
-- well inside a proxy's request limit however many streams are unreachable.
radioMetadataRefreshBudgetSeconds :: NominalDiffTime
radioMetadataRefreshBudgetSeconds = 40

-- | Read the ICY name and genre of a stream from its response headers. A
-- live stream's body never ends, so it is not read: the connection is closed
-- as soon as the headers arrive. The whole fetch is bounded as well, because
-- the response timeout alone does not cover a connection that never opens.
fetchRadioStreamMetadata :: Manager -> Text -> IO (Either Text StreamMetadata)
fetchRadioStreamMetadata manager url = do
  result <- fixedFailure "radio_fetch_failed" $ timeout 8000000 $ do
    req0 <- parseRequest (T.unpack url)
    let req = (hardenRadioFetchRequest req0)
          { requestHeaders = ("Icy-MetaData","1") : ("User-Agent","tdf-radio-metadata/1.0") : requestHeaders req0
          , responseTimeout = responseTimeoutMicro 5000000
          }
    withResponse req manager (pure . responseHeaders)
  pure $ case result of
    Left failure -> Left failure
    Right Nothing -> Left "radio_fetch_timed_out"
    Right (Just hdrs) ->
      let lookupTxt nameKey = TE.decodeUtf8With lenientDecode <$> lookupHeader nameKey hdrs
      in validateRadioFetchedMetadata StreamMetadata
           { smName = lookupTxt "icy-name", smGenre = lookupTxt "icy-genre" }

resolveRadioNowPlayingFetchResult
  :: Either Text (Maybe Text)
  -> Either ServerError RadioNowPlayingResult
resolveRadioNowPlayingFetchResult (Left _) =
  Left err502 { errBody = "Unable to fetch now-playing metadata" }
resolveRadioNowPlayingFetchResult (Right title) = do
  cleaned <- validateRadioNowPlayingTitle title
  let (artist, track) = maybe (Nothing, Nothing) splitStreamTitle cleaned
  Right (RadioNowPlayingResult cleaned artist track)

validateRadioNowPlayingTitle :: Maybe Text -> Either ServerError (Maybe Text)
validateRadioNowPlayingTitle mTxt =
  case fmap T.strip mTxt of
    Just txt | T.null txt -> Right Nothing
    Just txt
      | T.length txt > maxRadioNowPlayingTitleChars ->
          Left err502 { errBody = "Now-playing metadata title must be 512 characters or fewer" }
      | T.any isUnsafeRadioTextChar txt ->
          Left err502 { errBody = "Now-playing metadata title must not contain control or hidden formatting characters" }
      | otherwise -> Right (Just txt)
    _ -> Right Nothing

maxRadioNowPlayingTitleChars :: Int
maxRadioNowPlayingTitleChars = 512

splitStreamTitle :: Text -> (Maybe Text, Maybe Text)
splitStreamTitle title =
  let trimmed = T.strip title
      separators = [" - ", " -- ", " / ", " | ", " : "]
      splitOn sep =
        let (left, right) = T.breakOn sep trimmed
        in if T.null right
          then Nothing
          else
            let after = T.drop (T.length sep) right
                artist = T.strip left
                track = T.strip after
            in if T.null artist || T.null track
              then Nothing
              else Just (artist, track)
  in case catMaybes (map splitOn separators) of
       (artist, track):_ -> (Just artist, Just track)
       [] -> (Nothing, Nothing)

-- | The shared radio catalog (stream upserts, imports, metadata refreshes)
-- and the server-side stream fetches behind them are staff tools: the caller
-- must hold at least one module grant under a coherent role set. Accounts
-- with no module (Fan, Promoter, Agency, ...) keep their own presence routes
-- and the read-only search, but cannot rewrite the catalog or make the server
-- fetch URLs on their behalf.
-- | Every server-side radio fetch goes to a URL that was checked lexically
-- against private and reserved hosts. A redirect would move the request to a
-- host that was never checked, so none is followed: the 3xx answer is read as
-- it is. No cookie is kept between fetches.
hardenRadioFetchRequest :: Request -> Request
hardenRadioFetchRequest req = req { redirectCount = 0, cookieJar = Nothing }

validateRadioCatalogAccess :: AuthedUser -> Either ServerError ()
validateRadioCatalogAccess user
  | fromSqlKey (auPartyId user) <= 0 =
      Left err403 { errBody = "Valid authenticated party required" }
  | not (any (`hasModuleAccess` user) [minBound .. maxBound :: ModuleAccess]) =
      -- hasModuleAccess already requires coherent, unique role grants.
      Left err403 { errBody = "Radio catalog changes require a staff module grant" }
  | otherwise = Right ()

-- Regional and city selections identify countries of stations. Keep
-- each set separately so a facet can omit only its own selection.
radioScopeCte :: Text
radioScopeCte =
  "WITH input AS (SELECT " <> taxonomyInputColumnsSql <> "), scope AS (SELECT input.*, "
  <> "ARRAY(SELECT DISTINCT country_id FROM subdivision_reference WHERE id=ANY(tax_region_ids)) region_countries, "
  <> "ARRAY(SELECT DISTINCT country_id FROM city_reference WHERE id=ANY(tax_city_ids)) city_countries FROM input) "

radioCountryMatch :: Bool -> Bool -> Bool -> Text
radioCountryMatch includeCountry includeRegion includeCity =
  let country = if includeCountry then "(cardinality(tax_country_ids)=0 OR radio_stream.country_id=ANY(tax_country_ids))" else "TRUE"
      dimensions = [(ids, countries) | (enabled, ids, countries) <-
        [(includeRegion, "tax_region_ids", "region_countries"), (includeCity, "tax_city_ids", "city_countries")], enabled]
      emptyScope = T.intercalate " AND " ["cardinality(" <> ids <> ")=0" | (ids, _) <- dimensions]
      matches = ["radio_stream.country_id=ANY(" <> countries <> ")" | (_, countries) <- dimensions]
  in country <> case dimensions of
       [] -> ""
       _ -> " AND (" <> T.intercalate " OR " (("(" <> emptyScope <> ")") : matches) <> ")"

radioGenreMatch :: Text
radioGenreMatch = "taxonomy_genres_match(ARRAY[radio_stream.genre_id],tax_genre_ids)"

facetCounts :: Text -> Text
facetCounts query =
  "coalesce((SELECT jsonb_agg(jsonb_build_object('id',id,'count',total) ORDER BY total DESC,id) FROM ("
  <> query <> ") facet),'[]'::jsonb)"

placeCounts :: Text -> Text -> Bool -> Bool -> Bool -> Text
placeCounts table countryColumn includeCountry includeRegion includeCity = facetCounts
  ("SELECT place.id, stations.total FROM " <> table <> " place JOIN ("
   <> "SELECT radio_stream.country_id,count(*) total FROM radio_stream CROSS JOIN scope WHERE radio_stream.is_active AND "
   <> radioCountryMatch includeCountry includeRegion includeCity <> " AND " <> radioGenreMatch
   <> " GROUP BY radio_stream.country_id) stations ON stations.country_id=place." <> countryColumn)

radioFacetsQuery :: Text
radioFacetsQuery =
  radioScopeCte <> "SELECT jsonb_build_object('countries',"
  <> placeCounts "country_reference" "id" False True True
  <> ",'regions'," <> placeCounts "subdivision_reference" "country_id" True False True
  <> ",'cities'," <> placeCounts "city_reference" "country_id" True True False
  <> ",'genres'," <> facetCounts
       ("SELECT ancestor.id, count(*) total FROM radio_stream CROSS JOIN scope "
        <> "CROSS JOIN LATERAL unnest(taxonomy_genre_ancestors(ARRAY[radio_stream.genre_id])) ancestor(id) "
        <> "WHERE radio_stream.is_active AND radio_stream.genre_id IS NOT NULL AND "
        <> radioCountryMatch True True True <> " GROUP BY ancestor.id")
  <> ")"

radioServer
  :: forall m.
     ( MonadReader Env m
     , MonadIO m
     , MonadError ServerError m
     )
  => AuthedUser
  -> ServerT RadioAPI m
radioServer user =
       listAutoStopOptions
  :<|> searchStreams
  :<|> streamFacets
  :<|> upsertActive
  :<|> importStreams
  :<|> refreshMetadata
  :<|> nowPlaying
  :<|> createTransmission
  :<|> getSelfPresence
  :<|> upsertPresence
  :<|> clearPresence
  :<|> getPresenceByParty
  where
    listAutoStopOptions :: Maybe Text -> m RadioAutoStopOptionsDTO
    listAutoStopOptions requestedLocale = do
      Env{..} <- ask
      now <- liftIO getCurrentTime
      result <- liftIO $ flip runSqlPool envPool $ do
        catalogResult <- getBy (Catalog.UniqueCatalogDefinitionCode "radio-auto-stop-options")
        case catalogResult of
          Nothing -> pure Nothing
          Just (Entity catalogKey catalogValue) -> do
            publishedResult <- getBy
              (Catalog.UniqueWorkflowStateCode (Catalog.catalogDefinitionWorkflowId catalogValue) "published")
            case publishedResult of
              Nothing -> pure Nothing
              Just (Entity publishedKey _) -> do
                options <- selectList
                  [ Catalog.RadioAutoStopOptionCatalogId ==. catalogKey
                  , Catalog.RadioAutoStopOptionWorkflowStateId ==. publishedKey
                  , Catalog.RadioAutoStopOptionActive ==. True
                  , Catalog.RadioAutoStopOptionDeprecatedAt ==. Nothing
                  ]
                  [ Asc Catalog.RadioAutoStopOptionSortOrder
                  , Asc Catalog.RadioAutoStopOptionDurationMinutes
                  ]
                defaults <- selectList
                  [ Catalog.CatalogScopedDefaultCatalogId ==. catalogKey
                  , Catalog.CatalogScopedDefaultScopeKind ==. "radio-broadcast"
                  , Catalog.CatalogScopedDefaultScopeId ==. "global"
                  , Catalog.CatalogScopedDefaultLocaleId ==. Nothing
                  , Catalog.CatalogScopedDefaultActive ==. True
                  ]
                  []
                let effective defaultValue =
                      maybe True (<= now) (Catalog.catalogScopedDefaultEffectiveFrom defaultValue)
                        && maybe True (> now) (Catalog.catalogScopedDefaultEffectiveUntil defaultValue)
                    effectiveDefaults = filter (effective . entityVal) defaults
                case effectiveDefaults of
                  [Entity _ defaultValue]
                    | any
                        (\(Entity (Catalog.RadioAutoStopOptionKey optionId) _) -> optionId == Catalog.catalogScopedDefaultEntityId defaultValue)
                        options ->
                      pure (Just RadioAutoStopOptionsDTO
                        { raocCatalogId = case catalogKey of Catalog.CatalogDefinitionKey catalogId -> catalogId
                        , raocRevision = Catalog.catalogDefinitionCacheRevision catalogValue
                        , raocOptions = map (toAutoStopDTO requestedLocale (Catalog.catalogScopedDefaultEntityId defaultValue)) options
                        })
                  _ -> pure Nothing
      maybe
        (throwError err503 { errBody = "The persisted Radio auto-stop catalog or its single active default is unavailable" })
        pure
        result

    toAutoStopDTO :: Maybe Text -> UUID -> Entity Catalog.RadioAutoStopOption -> RadioAutoStopOptionDTO
    toAutoStopDTO requestedLocale defaultId (Entity (Catalog.RadioAutoStopOptionKey optionId) option) =
      let useEnglish = maybe False (T.isPrefixOf "en" . T.toLower . T.strip) requestedLocale
      in RadioAutoStopOptionDTO
          { rasoId = optionId
          , rasoCode = Catalog.radioAutoStopOptionCode option
          , rasoLabel = if useEnglish then Catalog.radioAutoStopOptionNameEn option else Catalog.radioAutoStopOptionNameEs option
          , rasoDescription = if useEnglish then Catalog.radioAutoStopOptionDescriptionEn option else Catalog.radioAutoStopOptionDescriptionEs option
          , rasoDurationMinutes = Catalog.radioAutoStopOptionDurationMinutes option
          , rasoDefaultForBroadcast = optionId == defaultId
          , rasoVersion = Catalog.radioAutoStopOptionVersion option
          }

    searchStreams :: Maybe UUID -> Maybe UUID -> [UUID] -> [UUID] -> [UUID] -> [UUID] -> m [RadioStreamDTO]
    searchStreams mCountryId mGenreId countryIds regionIds cityIds genreIds = do
      Env{..} <- ask
      result <- liftIO $ flip runSqlPool envPool $ do
        countryValidation <- validateActiveCountryReference "countryId" mCountryId
        genreValidation <- validatePublishedGenreReference "genreId" mGenreId
        case countryValidation >> genreValidation >> radioTaxonomyFilter (maybe [] pure mCountryId <> countryIds) regionIds cityIds (maybe [] pure mGenreId <> genreIds) of
          Left err -> pure (Left err)
          Right taxonomy -> do
            rows <- rawSql
              ( radioScopeCte <> "SELECT ?? FROM radio_stream CROSS JOIN scope WHERE radio_stream.is_active AND "
             <> radioCountryMatch True True True <> " AND " <> radioGenreMatch
             <> " ORDER BY radio_stream.updated_at DESC, radio_stream.id DESC LIMIT 400"
              )
              (taxonomyInputParams taxonomy)
            Right <$> buildRadioStreamDTOs rows
      either (throwError . radioCatalogValidationError) pure result

    -- Per-value counts for the radio filter (TAX-FILTER-001), under the same
    -- country scoping as the station list.
    streamFacets :: [UUID] -> [UUID] -> [UUID] -> [UUID] -> m Value
    streamFacets countryIds regionIds cityIds genreIds = do
      Env{..} <- ask
      result <- liftIO $ flip runSqlPool envPool $
        case radioTaxonomyFilter countryIds regionIds cityIds genreIds of
          Left err -> pure (Left err)
          Right taxonomy -> do
            rows <- rawSql
              radioFacetsQuery (taxonomyInputParams taxonomy) :: SqlPersistT IO [Single CMS.AesonValue]
            pure $ Right $ case rows of
              Single value : _ -> CMS.unAesonValue value
              [] -> Aeson.object []
      either (throwError . radioCatalogValidationError) pure result

    radioTaxonomyFilter :: [UUID] -> [UUID] -> [UUID] -> [UUID] -> Either Text TaxonomyFilter
    radioTaxonomyFilter = mkTaxonomyFilter

    upsertActive :: RadioStreamUpsert -> m RadioStreamDTO
    upsertActive payload = do
      either throwError pure (validateRadioCatalogAccess user)
      streamUrl <- either throwError pure (validateRadioStreamUrl (rsuStreamUrl payload))
      when (isLegacyBroadcastUrl streamUrl) $ throwError nativeBroadcastUnavailable
      name <- either throwError pure $
        validateRadioOptionalMetadataField "rsuName" 160 (rsuName payload)
      either throwError pure $
        validateRadioCountryMutation (rsuCountryId payload) (rsuClearCountry payload)
      either throwError pure $
        validateRadioGenreMutation (rsuGenreId payload) (rsuClearGenre payload)
      now <- liftIO getCurrentTime
      Env{..} <- ask
      let normalizedPayload = payload
            { rsuStreamUrl = streamUrl
            , rsuName      = name
            }
      result <- liftIO $ flip runSqlPool envPool $ do
        countryValidation <- validateActiveCountryReference "rsuCountryId" (rsuCountryId normalizedPayload)
        genreValidation <- validatePublishedGenreReference "rsuGenreId" (rsuGenreId normalizedPayload)
        case countryValidation >> genreValidation of
          Left err -> pure (Left err)
          Right _ -> do
            (entity, _) <- saveStream now normalizedPayload
            dtos <- buildRadioStreamDTOs [entity]
            pure $ case dtos of
              [dto] -> Right dto
              _     -> Left "radio stream DTO construction failed"
      either (throwError . radioCatalogValidationError) pure result

    importStreams :: RadioImportRequest -> m RadioImportResult
    importStreams RadioImportRequest{..} = do
      either throwError pure (validateRadioCatalogAccess user)
      cleanedSources <- either throwError pure (validateRadioImportSources rirSources)
      cap <- either throwError pure (validateRadioImportLimit rirLimit)
      manager <- pure sharedTlsManager
      fetchedResults <- liftIO $
        forM cleanedSources $ \src -> do
          res <- fixedFailure "source_fetch_failed" (fetchSource manager src)
          pure $ case res of
            Left failure               -> Left (src, failure)
            Right items                -> Right (src, items)
      let successes = [ (src, items) | Right (src, items) <- fetchedResults ]
          failedSources = [ src | Left (src, _) <- fetchedResults ]
          fetched = [ (src, item) | (src, items) <- successes, item <- items ]
      let deduped =
            take cap
              . Map.elems
              . foldl' (\m pair@(_, item) -> Map.insertWith (const id) (T.toLower (ricStreamUrl item)) pair m) Map.empty
              . catMaybes
              $ map (\(src, item) -> fmap ((,) src) (normalizeImportCandidate item)) fetched
      now <- liftIO getCurrentTime
      Env{..} <- ask
      (inserted, updated) <- liftIO $ flip runSqlPool envPool $ do
        results <- forM deduped $ \(source, candidate) -> do
          countryResolution <- traverse resolveObservedCountry (ricObservedCountry candidate)
          genreResolution <- traverse resolveObservedGenre (ricObservedGenre candidate)
          let payload = RadioStreamUpsert
                { rsuStreamUrl = ricStreamUrl candidate
                , rsuName = ricName candidate
                , rsuCountryId = countryResolution >>= ocrCountryId
                , rsuClearCountry = Just False
                , rsuGenreId = genreResolution >>= ogrGenreId
                , rsuClearGenre = Just False
                }
          result@(Entity streamId _, _) <- saveStream now payload
          forM_ countryResolution (recordCountryObservation now streamId source)
          forM_ genreResolution (recordGenreObservation now streamId source)
          pure result
        let insCount = length (filter snd results)
            updCount = length results - insCount
        pure (insCount, updCount)
      pure RadioImportResult
        { rirProcessed = length deduped
        , rirInserted  = inserted
        , rirUpdated   = updated
        , rirSources   = cleanedSources
        , rirFailed    = length failedSources
        , rirFailedSources = failedSources
        }

    refreshMetadata :: RadioMetadataRefreshRequest -> m RadioMetadataRefreshResult
    refreshMetadata RadioMetadataRefreshRequest{..} = do
      either throwError pure (validateRadioCatalogAccess user)
      cap <- either throwError pure (validateRadioMetadataRefreshLimit rmrLimit)
      let onlyMissing = fromMaybe False rmrOnlyMissing
      now <- liftIO getCurrentTime
      Env{..} <- ask
      rows <- liftIO $ flip runSqlPool envPool $
        selectList [RadioStreamIsActive ==. True] []
      let candidates = radioMetadataRefreshCandidates onlyMissing cap rows
          manager = sharedTlsManager
          refreshOne (Entity sid stream) = do
            -- Stored URLs predate or bypass the current host rules; check again before fetching.
            metaResult <- case validateRadioStreamUrl (radioStreamStreamUrl stream) of
              Left _ -> pure (Left "radio_stream_url_rejected")
              Right safeUrl -> fetchRadioStreamMetadata manager safeUrl
            case metaResult of
              Left _ -> do
                flip runSqlPool envPool $
                  update sid [RadioStreamLastCheckedAt =. Just now]
                pure False
              Right StreamMetadata{..} -> do
                flip runSqlPool envPool $ do
                  resolution <- traverse resolveObservedGenre smGenre
                  forM_ resolution (recordGenreObservation now sid "icy-metadata")
                  update sid
                    [ RadioStreamName =. (smName <|> radioStreamName stream)
                    , RadioStreamGenreId =. maybe (radioStreamGenreId stream) ogrGenreId resolution
                    , RadioStreamLastCheckedAt =. Just now
                    , RadioStreamUpdatedAt =. now
                    ]
                pure True
          -- Streams left over when the budget runs out come first in the next request.
          refreshWithinBudget done [] = pure (reverse done)
          refreshWithinBudget done (candidate : rest) = do
            elapsed <- (`diffUTCTime` now) <$> getCurrentTime
            if elapsed >= radioMetadataRefreshBudgetSeconds
              then pure (reverse done)
              else do
                outcome <- refreshOne candidate
                refreshWithinBudget (outcome : done) rest
      results <- liftIO (refreshWithinBudget [] candidates)
      let processed = length results
          updated = length (filter id results)
          failed = processed - updated
      pure RadioMetadataRefreshResult
        { rmrProcessed = processed
        , rmrUpdated   = updated
        , rmrFailed    = failed
        }

    nowPlaying :: RadioNowPlayingRequest -> m RadioNowPlayingResult
    nowPlaying RadioNowPlayingRequest{..} = do
      either throwError pure (validateRadioCatalogAccess user)
      streamUrl <- either throwError pure (validateRadioStreamUrl rnpStreamUrl)
      manager <- pure sharedTlsManager
      result <- liftIO $ fetchNowPlaying manager streamUrl
      either throwError pure (resolveRadioNowPlayingFetchResult result)

    saveStream :: UTCTime -> RadioStreamUpsert -> SqlPersistT IO (Entity RadioStream, Bool)
    saveStream now RadioStreamUpsert{..} = do
      let streamUrl = T.strip rsuStreamUrl
          name      = normalizeMaybe rsuName
      mExisting <- getBy (UniqueRadioStreamUrl streamUrl)
      case mExisting of
        Nothing -> do
          let record = RadioStream
                { radioStreamStreamUrl = streamUrl
                , radioStreamName = name
                , radioStreamCountry = Nothing
                , radioStreamCountryId = rsuCountryId
                , radioStreamGenre = Nothing
                , radioStreamGenreId = rsuGenreId
                , radioStreamIsActive = True
                , radioStreamLastCheckedAt = Just now
                , radioStreamCreatedAt = now
                , radioStreamUpdatedAt = now
                }
          newId <- insert record
          pure (Entity newId record, True)
        Just (Entity sid old) -> do
          let merged = old
                { radioStreamName = name <|> radioStreamName old
                , radioStreamCountryId =
                    if fromMaybe False rsuClearCountry
                      then Nothing
                      else rsuCountryId <|> radioStreamCountryId old
                , radioStreamGenreId =
                    if fromMaybe False rsuClearGenre
                      then Nothing
                      else rsuGenreId <|> radioStreamGenreId old
                , radioStreamIsActive = True
                , radioStreamLastCheckedAt = Just now
                , radioStreamUpdatedAt = now
                }
          update sid
            [ RadioStreamName =. radioStreamName merged
            , RadioStreamCountryId =. radioStreamCountryId merged
            , RadioStreamGenreId =. radioStreamGenreId merged
            , RadioStreamIsActive =. True
            , RadioStreamLastCheckedAt =. Just now
            , RadioStreamUpdatedAt =. now
            ]
          pure (Entity sid merged, False)

    normalizeMaybe :: Maybe Text -> Maybe Text
    normalizeMaybe mTxt =
      case fmap T.strip mTxt of
        Just txt | not (T.null txt) -> Just txt
        _                           -> Nothing

    normalizeImportCandidate :: RadioImportCandidate -> Maybe RadioImportCandidate
    normalizeImportCandidate rawCandidate =
      let normalized = rawCandidate
            { ricStreamUrl = T.strip (ricStreamUrl rawCandidate)
            , ricName = normalizeMaybe (ricName rawCandidate)
            , ricObservedCountry = normalizeMaybe (ricObservedCountry rawCandidate)
            , ricObservedGenre = normalizeMaybe (ricObservedGenre rawCandidate)
            }
      in case validateRadioStreamUrl (ricStreamUrl normalized) of
          Right validUrl | isStreamUrl validUrl ->
            Just normalized { ricStreamUrl = validUrl }
          _ ->
            Nothing

    validateActiveCountryReference :: Text -> Maybe UUID -> SqlPersistT IO (Either Text ())
    validateActiveCountryReference _ Nothing = pure (Right ())
    validateActiveCountryReference fieldName (Just countryId) = do
      mCountry <- get (Catalog.CountryReferenceKey countryId)
      pure $ case mCountry of
        Just country
          | Catalog.countryReferenceActive country
          , isNothing (Catalog.countryReferenceDeprecatedAt country) -> Right ()
        _ -> Left (fieldName <> " must reference an active country")

    validatePublishedGenreReference :: Text -> Maybe UUID -> SqlPersistT IO (Either Text ())
    validatePublishedGenreReference _ Nothing = pure (Right ())
    validatePublishedGenreReference fieldName (Just genreId) =
      fmap (fmap (const ())) (resolvePublishedGenreSelections fieldName [genreId])

    resolveObservedCountry :: Text -> SqlPersistT IO ObservedCountryResolution
    resolveObservedCountry originalValue = do
      let normalizedValue = T.toLower (T.strip originalValue)
      rows <- rawSql
        "SELECT DISTINCT id FROM country_reference WHERE active AND deprecated_at IS NULL AND ? IN (lower(btrim(alpha2)), lower(btrim(alpha3)), lower(btrim(name_es)), lower(btrim(name_en))) ORDER BY id"
        [PersistText normalizedValue]
      let candidateIds = [countryId | Single countryId <- rows]
          resolvedCountryId = case candidateIds of
            [countryId] -> Just countryId
            _           -> Nothing
          status = case candidateIds of
            []  -> "unresolved"
            [_] -> "mapped"
            _   -> "ambiguous"
      pure ObservedCountryResolution
        { ocrOriginalValue = T.strip originalValue
        , ocrNormalizedValue = normalizedValue
        , ocrCandidateIds = candidateIds
        , ocrCountryId = resolvedCountryId
        , ocrStatus = status
        }

    recordCountryObservation
      :: UTCTime
      -> RadioStreamId
      -> Text
      -> ObservedCountryResolution
      -> SqlPersistT IO ()
    recordCountryObservation now streamId source ObservedCountryResolution{..} = do
      mExisting <- getBy (UniqueRadioStreamCountryObservation streamId ocrNormalizedValue source)
      observationId <- case mExisting of
        Nothing -> insert RadioStreamCountryObservation
          { radioStreamCountryObservationStreamId = streamId
          , radioStreamCountryObservationOriginalValue = ocrOriginalValue
          , radioStreamCountryObservationNormalizedValue = ocrNormalizedValue
          , radioStreamCountryObservationCountryId = ocrCountryId
          , radioStreamCountryObservationStatus = ocrStatus
          , radioStreamCountryObservationSource = source
          , radioStreamCountryObservationFirstObservedAt = now
          , radioStreamCountryObservationLastObservedAt = now
          , radioStreamCountryObservationObservationCount = 1
          }
        Just (Entity existingId _) -> do
          update existingId
            [ RadioStreamCountryObservationOriginalValue =. ocrOriginalValue
            , RadioStreamCountryObservationCountryId =. ocrCountryId
            , RadioStreamCountryObservationStatus =. ocrStatus
            , RadioStreamCountryObservationLastObservedAt =. now
            , RadioStreamCountryObservationObservationCount +=. 1
            ]
          pure existingId
      updateWhere
        [RadioStreamCountryObservationCandidateObservationId ==. observationId]
        [RadioStreamCountryObservationCandidateActive =. False]
      forM_ ocrCandidateIds $ \countryId -> do
        let candidateKey = RadioStreamCountryObservationCandidateKey observationId countryId
        mCandidate <- get candidateKey
        case mCandidate of
          Nothing -> repsert candidateKey RadioStreamCountryObservationCandidate
            { radioStreamCountryObservationCandidateObservationId = observationId
            , radioStreamCountryObservationCandidateCountryId = countryId
            , radioStreamCountryObservationCandidateActive = True
            , radioStreamCountryObservationCandidateFirstMatchedAt = now
            , radioStreamCountryObservationCandidateLastMatchedAt = now
            }
          Just _ -> update candidateKey
            [ RadioStreamCountryObservationCandidateActive =. True
            , RadioStreamCountryObservationCandidateLastMatchedAt =. now
            ]

    resolveObservedGenre :: Text -> SqlPersistT IO ObservedGenreResolution
    resolveObservedGenre originalValue = do
      let normalizedValue = T.toLower (T.strip originalValue)
      rows <- rawSql
        "SELECT DISTINCT genre.id FROM genre JOIN catalog_definition catalog ON catalog.id=genre.catalog_id AND catalog.code='genres' AND catalog.active JOIN workflow_state state ON state.id=genre.workflow_state_id AND state.code='published' AND state.active WHERE genre.active AND ? IN (lower(btrim(genre.code)), lower(btrim(genre.name_es)), lower(btrim(genre.name_en))) ORDER BY genre.id"
        [PersistText normalizedValue]
      let candidateIds = [genreId | Single genreId <- rows]
          resolvedGenreId = case candidateIds of
            [genreId] -> Just genreId
            _         -> Nothing
          status = case candidateIds of
            []  -> "unresolved"
            [_] -> "mapped"
            _   -> "ambiguous"
      pure ObservedGenreResolution
        { ogrOriginalValue = T.strip originalValue
        , ogrNormalizedValue = normalizedValue
        , ogrCandidateIds = candidateIds
        , ogrGenreId = resolvedGenreId
        , ogrStatus = status
        }

    recordGenreObservation
      :: UTCTime
      -> RadioStreamId
      -> Text
      -> ObservedGenreResolution
      -> SqlPersistT IO ()
    recordGenreObservation now streamId source ObservedGenreResolution{..} = do
      mExisting <- getBy (UniqueRadioStreamGenreObservation streamId ogrNormalizedValue source)
      observationId <- case mExisting of
        Nothing -> insert RadioStreamGenreObservation
          { radioStreamGenreObservationStreamId = streamId
          , radioStreamGenreObservationOriginalValue = ogrOriginalValue
          , radioStreamGenreObservationNormalizedValue = ogrNormalizedValue
          , radioStreamGenreObservationGenreId = ogrGenreId
          , radioStreamGenreObservationStatus = ogrStatus
          , radioStreamGenreObservationSource = source
          , radioStreamGenreObservationFirstObservedAt = now
          , radioStreamGenreObservationLastObservedAt = now
          , radioStreamGenreObservationObservationCount = 1
          }
        Just (Entity existingId _) -> do
          update existingId
            [ RadioStreamGenreObservationOriginalValue =. ogrOriginalValue
            , RadioStreamGenreObservationGenreId =. ogrGenreId
            , RadioStreamGenreObservationStatus =. ogrStatus
            , RadioStreamGenreObservationLastObservedAt =. now
            , RadioStreamGenreObservationObservationCount +=. 1
            ]
          pure existingId
      updateWhere
        [RadioStreamGenreObservationCandidateObservationId ==. observationId]
        [RadioStreamGenreObservationCandidateActive =. False]
      forM_ ogrCandidateIds $ \genreId -> do
        let candidateKey = RadioStreamGenreObservationCandidateKey observationId genreId
        mCandidate <- get candidateKey
        case mCandidate of
          Nothing -> repsert candidateKey RadioStreamGenreObservationCandidate
            { radioStreamGenreObservationCandidateObservationId = observationId
            , radioStreamGenreObservationCandidateGenreId = genreId
            , radioStreamGenreObservationCandidateActive = True
            , radioStreamGenreObservationCandidateFirstMatchedAt = now
            , radioStreamGenreObservationCandidateLastMatchedAt = now
            }
          Just _ -> update candidateKey
            [ RadioStreamGenreObservationCandidateActive =. True
            , RadioStreamGenreObservationCandidateLastMatchedAt =. now
            ]

    fetchSource :: Manager -> Text -> IO [RadioImportCandidate]
    fetchSource manager src = do
      req0 <- parseRequest (T.unpack (canonicalRadioImportSource src))
      resp <- httpLbs (hardenRadioFetchRequest req0 { responseTimeout = responseTimeoutMicro 10000000 }) manager
      let bodyTxt = TE.decodeUtf8 (BL.toStrict (responseBody resp))
          csvItems = parseCsvStreams bodyTxt
      if not (null csvItems)
        then pure csvItems
        else pure (map toStreamUpsert (extractUrls bodyTxt))

    parseCsvStreams :: Text -> [RadioImportCandidate]
    parseCsvStreams body =
      let ls = filter (not . T.null) (T.lines body)
      in case ls of
           [] -> []
           (header:rows) ->
             let cols = map (T.toLower . T.strip) (T.splitOn "," header)
                 mUrlIdx = findIndex (`elem` ["url","stream","stream_url","streamurl"]) cols
                 mNameIdx = findIndex (`elem` ["name","title","station","label"]) cols
                 mCountryIdx = findIndex (`elem` ["country","nation"]) cols
                 mGenreIdx = findIndex (`elem` ["genre","style"]) cols
                 pick idx cells = idx >>= (\i -> if i < length cells then Just (cells !! i) else Nothing)
             in catMaybes $ map (\row ->
                  let cells = map T.strip (T.splitOn "," row)
                      url = pick mUrlIdx cells
                  in case url of
                       Nothing -> Nothing
                       Just u  ->
                         Just RadioImportCandidate
                           { ricStreamUrl = u
                           , ricName      = pick mNameIdx cells
                           , ricObservedCountry = pick mCountryIdx cells
                           , ricObservedGenre = pick mGenreIdx cells
                           }
                 ) rows

    extractUrls :: Text -> [Text]
    extractUrls body =
      let tokens = concatMap (T.split (`elem` ['"', '\'', '<', '>', '(', ')', '[', ']', ',', ';', '|'])) (T.words body)
          urls = filter isStreamUrl tokens
          dedup = Map.elems (foldl' (\m u -> Map.insertWith (const id) (T.toLower u) u m) Map.empty urls)
      in dedup

    isStreamUrl :: Text -> Bool
    isStreamUrl url =
      let lower = T.toLower url
          hasProto = "http://" `T.isPrefixOf` lower || "https://" `T.isPrefixOf` lower
          hasExt = any (`T.isInfixOf` lower) [".m3u", ".pls", ".aac", ".mp3", ".stream", "/stream"]
      in hasProto && hasExt

    toStreamUpsert :: Text -> RadioImportCandidate
    toStreamUpsert url =
      RadioImportCandidate
        { ricStreamUrl = url
        , ricName = Just (deriveName url)
        , ricObservedCountry = Nothing
        , ricObservedGenre = Nothing
        }

    deriveName :: Text -> Text
    deriveName url =
      let noProto = fromMaybe url (T.stripPrefix "https://" url <|> T.stripPrefix "http://" url)
          host = T.takeWhile (/= '/') noProto
      in if T.null host then "Radio" else host

    fetchNowPlaying :: Manager -> Text -> IO (Either Text (Maybe Text))
    fetchNowPlaying manager url = do
      result <- fixedFailure "radio_fetch_failed" $ do
        req0 <- parseRequest (T.unpack url)
        let req = (hardenRadioFetchRequest req0)
              { requestHeaders = ("Icy-MetaData","1") : ("User-Agent","tdf-radio-now-playing/1.0") : requestHeaders req0
              , responseTimeout = responseTimeoutMicro 5000000
              }
        withResponse req manager $ \resp -> do
          case parseIcyMetaInt (responseHeaders resp) of
            Nothing -> pure Nothing
            Just metaInt -> readIcyStreamTitle (responseBody resp) metaInt 2
      pure $ case result of
        Left failure -> Left failure
        Right title -> Right title

    parseIcyMetaInt :: [(CI.CI BS.ByteString, BS.ByteString)] -> Maybe Int
    parseIcyMetaInt hdrs =
      lookupHeader "icy-metaint" hdrs >>= parseIcyMetaIntHeader

    readIcyStreamTitle :: BodyReader -> Int -> Int -> IO (Maybe Text)
    readIcyStreamTitle body metaInt attempts = go BS.empty attempts
      where
        go _ 0 = pure Nothing
        go leftover remaining = do
          (audioChunk, rest) <- readExact body metaInt leftover
          if BS.length audioChunk < metaInt
            then pure Nothing
            else do
              (lenChunk, _restLen) <- readExact body 1 rest
              case BS.uncons lenChunk of
                Nothing -> pure Nothing
                Just (lenByte, restMetaStart) -> do
                  let metaLen = fromIntegral lenByte * 16
                  if metaLen <= 0
                    then go restMetaStart (remaining - 1)
                    else do
                      (metaChunk, restMeta) <- readExact body metaLen restMetaStart
                      if BS.length metaChunk < metaLen
                        then pure Nothing
                        else case parseStreamTitle metaChunk of
                               Just title -> pure (Just title)
                               Nothing -> go restMeta (remaining - 1)

    readExact :: BodyReader -> Int -> BS.ByteString -> IO (BS.ByteString, BS.ByteString)
    readExact _ need leftover | need <= 0 = pure (BS.empty, leftover)
    readExact _ need leftover | BS.length leftover >= need =
      let (wanted, rest) = BS.splitAt need leftover
      in pure (wanted, rest)
    readExact body need leftover = do
      chunk <- brRead body
      if BS.null chunk
        then pure (leftover, BS.empty)
        else readExact body need (BS.append leftover chunk)

    parseStreamTitle :: BS.ByteString -> Maybe Text
    parseStreamTitle raw =
      let decoded = TE.decodeUtf8With lenientDecode raw
          cleaned = T.strip (T.takeWhile (/= '\0') decoded)
      in extractFieldInsensitive "StreamTitle" cleaned

    extractFieldInsensitive :: Text -> Text -> Maybe Text
    extractFieldInsensitive field txt =
      let lowerTxt = T.toLower txt
          singleMarker = T.toLower field <> "='"
          doubleMarker = T.toLower field <> "=\""
          extract marker quoteChar =
            let (before, rest) = T.breakOn marker lowerTxt
            in if T.null rest
              then Nothing
              else
                let idx = T.length before + T.length marker
                    after = T.drop idx txt
                    value = T.takeWhile (/= quoteChar) after
                    trimmed = T.strip value
                in if T.null trimmed then Nothing else Just trimmed
      in extract singleMarker '\'' <|> extract doubleMarker '"'

    buildRadioStreamDTOs :: [Entity RadioStream] -> SqlPersistT IO [RadioStreamDTO]
    buildRadioStreamDTOs streams = do
      let countryIds = Map.keys . Map.fromList $
            [ (countryId, ())
            | Entity _ stream <- streams
            , Just countryId <- [radioStreamCountryId stream]
            ]
          genreIds = Map.keys . Map.fromList $
            [ (genreId, ())
            | Entity _ stream <- streams
            , Just genreId <- [radioStreamGenreId stream]
            ]
      countryRows <- if null countryIds
        then pure []
        else selectList [Catalog.CountryReferenceId <-. map Catalog.CountryReferenceKey countryIds] []
      genreRows <- if null genreIds
        then pure []
        else selectList [Catalog.GenreId <-. map Catalog.GenreKey genreIds] []
      let countryLabels = Map.fromList
            [ (countryId, Catalog.countryReferenceNameEs country)
            | Entity (Catalog.CountryReferenceKey countryId) country <- countryRows
            ]
          genreLabels = Map.fromList
            [ (genreId, Catalog.genreNameEs genre)
            | Entity (Catalog.GenreKey genreId) genre <- genreRows
            ]
          toDTO (Entity sid RadioStream{..}) =
            RadioStreamDTO
              { rsId = fromIntegral (fromSqlKey sid) :: Int64
              , rsName = radioStreamName
              , rsStreamUrl = radioStreamStreamUrl
              , rsCountryId = radioStreamCountryId
              , rsCountry = radioStreamCountryId >>= (`Map.lookup` countryLabels)
              , rsGenreId = radioStreamGenreId
              , rsGenre = radioStreamGenreId >>= (`Map.lookup` genreLabels)
              , rsActive = radioStreamIsActive
              , rsLastCheckedAt = radioStreamLastCheckedAt
              }
      pure (map toDTO (filter (not . isLegacyBroadcastUrl . radioStreamStreamUrl . entityVal) streams))

    getSelfPresence :: m (Maybe RadioPresenceDTO)
    getSelfPresence = fetchPresence (auPartyId user)

    getPresenceByParty :: Int64 -> m (Maybe RadioPresenceDTO)
    getPresenceByParty partyId = do
      when (partyId <= 0) $
        throwError err400 { errBody = "Invalid party id" }
      fetchPresence (toSqlKey partyId)

    fetchPresence :: PartyId -> m (Maybe RadioPresenceDTO)
    fetchPresence partyId = do
      Env{..} <- ask
      liftIO $ flip runSqlPool envPool $ do
        mRow <- selectFirst [PartyRadioPresencePartyId ==. partyId] []
        pure (presenceToDTO <$> (mRow >>= \row ->
          if isLegacyBroadcastUrl (partyRadioPresenceStreamUrl (entityVal row)) then Nothing else Just row))

    upsertPresence :: RadioPresenceUpsert -> m RadioPresenceDTO
    upsertPresence RadioPresenceUpsert{..} = do
      streamUrl <- either throwError pure (validateRadioStreamUrl rpuStreamUrl)
      when (isLegacyBroadcastUrl streamUrl) $ throwError nativeBroadcastUnavailable
      name <- either throwError pure $
        validateRadioOptionalMetadataField "rpuStationName" 160 rpuStationName
      stationId <- either throwError pure $
        validateRadioOptionalMetadataField "rpuStationId" 160 rpuStationId
      now <- liftIO getCurrentTime
      Env{..} <- ask
      entity <- liftIO $ flip runSqlPool envPool $ do
        mExisting <- getBy (UniquePartyPresence (auPartyId user))
        case mExisting of
          Nothing -> do
            let rec = PartyRadioPresence
                  { partyRadioPresencePartyId     = auPartyId user
                  , partyRadioPresenceStreamUrl   = streamUrl
                  , partyRadioPresenceStationName = name
                  , partyRadioPresenceStationId   = stationId
                  , partyRadioPresenceUpdatedAt   = now
                  }
            newId <- insert rec
            pure (Entity newId rec)
          Just (Entity pid old) -> do
            let streamChanged = streamUrl /= partyRadioPresenceStreamUrl old
                merged = old
                  { partyRadioPresenceStreamUrl   = streamUrl
                  -- Station metadata must describe the active stream. If the stream
                  -- changes and no fresh label arrives, clear the stale station info.
                  , partyRadioPresenceStationName =
                      if streamChanged
                        then name
                        else name <|> partyRadioPresenceStationName old
                  , partyRadioPresenceStationId   =
                      if streamChanged
                        then stationId
                        else stationId <|> partyRadioPresenceStationId old
                  , partyRadioPresenceUpdatedAt   = now
                  }
            update pid
              [ PartyRadioPresenceStreamUrl   =. partyRadioPresenceStreamUrl merged
              , PartyRadioPresenceStationName =. partyRadioPresenceStationName merged
              , PartyRadioPresenceStationId   =. partyRadioPresenceStationId merged
              , PartyRadioPresenceUpdatedAt   =. now
              ]
            pure (Entity pid merged)
      pure (presenceToDTO entity)

    clearPresence :: m NoContent
    clearPresence = do
      Env{..} <- ask
      liftIO $ flip runSqlPool envPool $
        deleteBy (UniquePartyPresence (auPartyId user))
      pure NoContent

    presenceToDTO :: Entity PartyRadioPresence -> RadioPresenceDTO
    presenceToDTO (Entity _ PartyRadioPresence{..}) =
      RadioPresenceDTO
        { rpPartyId     = fromIntegral (fromSqlKey partyRadioPresencePartyId)
        , rpStreamUrl   = partyRadioPresenceStreamUrl
        , rpStationName = partyRadioPresenceStationName
        , rpStationId   = partyRadioPresenceStationId
        , rpUpdatedAt   = partyRadioPresenceUpdatedAt
        }

    createTransmission :: RadioTransmissionRequest -> m RadioTransmissionInfo
    createTransmission _ = throwError nativeBroadcastUnavailable
