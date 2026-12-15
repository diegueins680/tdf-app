{-# LANGUAGE OverloadedStrings #-}

-- | EVT-TOURNAMENT-001: the pure rules of a single-elimination pairs
-- tournament (formal/system/event-pairs-tournament.md): the reproducible draw,
-- byes, where the winner and the loser of a match go, what a valid result is,
-- the podium, and the normalisation of what a pair types when it signs up.
-- Nothing here reads a clock, a database or a random source.
module TDF.Events.TournamentBracket
  ( minDrawPairs
  , maxDrawPairs
  , bracketSize
  , roundCount
  , seedOrder
  , shuffleWithSeed
  , thirdPlaceEffective
  , PlannedMatch (..)
  , BracketPlan (..)
  , planBracket
  , Side (..)
  , winnerTarget
  , loserTarget
  , MatchScore (..)
  , validateMatchScore
  , MatchOutcome (..)
  , Podium (..)
  , podiumFrom
  , bracketFinished
  , normalizePersonName
  , normalizePairName
  , normalizeContactPhone
  , phoneDedupeDigits
  , normalizeContactEmail
  , pairDedupeKey
  , pairLabel
  ) where

import Data.Bits (shiftR, xor)
import Data.Char (isControl, isDigit, isSpace)
import Data.List (find, sort)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word64)

minDrawPairs :: Int
minDrawPairs = 2

maxDrawPairs :: Int
maxDrawPairs = 256

-- | Smallest power of two that holds every pair (at least 2).
bracketSize :: Int -> Int
bracketSize pairs = until (>= max 2 pairs) (* 2) 2

-- | Rounds of a bracket of this size: 2 -> 1, 4 -> 2, 8 -> 3.
roundCount :: Int -> Int
roundCount size = length (takeWhile (< size) (iterate (* 2) 1))

-- | Seeds in first-round slot order: slots @2i@ and @2i+1@ meet. Every match
-- joins seeds that add up to @size + 1@ and lists the lower seed first, so
-- seed 1 and seed 2 can only meet in the final.
seedOrder :: Int -> [Int]
seedOrder size = go [1]
  where
    go seeds
      | length seeds >= size = seeds
      | otherwise =
          let total = 2 * length seeds + 1
          in go (concatMap (\seed -> [seed, total - seed]) seeds)

-- SplitMix64: fixed here, not taken from a library, so a stored seed keeps
-- producing the same draw after dependency upgrades.
splitMixNext :: Word64 -> (Word64, Word64)
splitMixNext state =
  let next = state + 0x9e3779b97f4a7c15
      z1 = (next `xor` (next `shiftR` 30)) * 0xbf58476d1ce4e5b9
      z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d049bb133111eb
  in (z2 `xor` (z2 `shiftR` 31), next)

-- | A permutation of the list that depends only on the seed and the order of
-- the input. The modulo bias is below 2^-55 for the sizes a draw admits.
shuffleWithSeed :: Word64 -> [a] -> [a]
shuffleWithSeed = go
  where
    go _ [] = []
    go state items =
      let (value, next) = splitMixNext state
          index = fromIntegral (value `mod` fromIntegral (length items)) :: Int
          (before, rest) = splitAt index items
      in case rest of
           chosen : after -> chosen : go next (before ++ after)
           [] -> []

-- | A third-place match needs two semi-final losers, which a draw of fewer
-- than four pairs does not produce.
thirdPlaceEffective :: Bool -> Int -> Bool
thirdPlaceEffective requested pairs = requested && pairs >= 4

data PlannedMatch a = PlannedMatch
  { pmRound :: Int
  , pmPosition :: Int
  , pmThirdPlace :: Bool
  , pmPairA :: Maybe a
  , pmPairB :: Maybe a
  , pmBye :: Bool
  , pmWinner :: Maybe a
  }
  deriving (Eq, Show)

data BracketPlan a = BracketPlan
  { bpSize :: Int
  , bpRounds :: Int
  , bpThirdPlace :: Bool
  , bpSeeds :: [(Int, a)]
  -- ^ Seed number (from 1) of each pair, in seed order.
  , bpMatches :: [PlannedMatch a]
  }
  deriving (Eq, Show)

-- | The whole bracket for the given pairs. The caller passes the pairs in a
-- canonical order (ascending id) so the stored seed reproduces the draw.
-- Seeds beyond the number of pairs are byes: they sit opposite the lowest
-- seeds, never opposite each other, and their opponent is already placed in
-- the second round.
planBracket :: Bool -> Word64 -> [a] -> Either Text (BracketPlan a)
planBracket thirdPlaceRequested seed pairs
  | pairCount < minDrawPairs = Left "A draw needs at least two pairs"
  | pairCount > maxDrawPairs = Left "A draw admits at most 256 pairs"
  | otherwise =
      Right BracketPlan
        { bpSize = size
        , bpRounds = rounds
        , bpThirdPlace = third
        , bpSeeds = seeded
        , bpMatches = firstRound ++ laterRounds ++ thirdPlaceMatch
        }
  where
    pairCount = length pairs
    size = bracketSize pairCount
    rounds = roundCount size
    third = thirdPlaceEffective thirdPlaceRequested pairCount
    seeded = zip [1 ..] (shuffleWithSeed seed pairs)
    bySeed number = lookup number seeded
    slots = map bySeed (seedOrder size)
    firstRound =
      [ PlannedMatch
          { pmRound = 1
          , pmPosition = position
          , pmThirdPlace = False
          , pmPairA = pairA
          , pmPairB = pairB
          , pmBye = bye
          , pmWinner = if bye then pairA else Nothing
          }
      | (position, (pairA, pairB)) <- zip [0 ..] (pairUp slots)
      , let bye = isJust pairA && not (isJust pairB)
      ]
    byeWinner position =
      find (\match -> pmPosition match == position && pmBye match) firstRound >>= pmWinner
    laterRounds =
      [ PlannedMatch
          { pmRound = roundNumber
          , pmPosition = position
          , pmThirdPlace = False
          , pmPairA = if roundNumber == 2 then byeWinner (2 * position) else Nothing
          , pmPairB = if roundNumber == 2 then byeWinner (2 * position + 1) else Nothing
          , pmBye = False
          , pmWinner = Nothing
          }
      | roundNumber <- [2 .. rounds]
      , position <- [0 .. size `div` (2 ^ roundNumber) - 1]
      ]
    thirdPlaceMatch =
      [ PlannedMatch rounds 1 True Nothing Nothing False Nothing | third ]

pairUp :: [a] -> [(a, a)]
pairUp (first : second : rest) = (first, second) : pairUp rest
pairUp _ = []

data Side = SideA | SideB
  deriving (Eq, Show)

sideFor :: Int -> Side
sideFor position = if even position then SideA else SideB

-- | Where the winner of a bracket match goes: (round, position, side). The
-- final and the third-place match feed nothing.
winnerTarget :: Int -> Int -> Int -> Maybe (Int, Int, Side)
winnerTarget rounds roundNumber position
  | roundNumber >= rounds = Nothing
  | otherwise = Just (roundNumber + 1, position `div` 2, sideFor position)

-- | Where the loser of a semi-final goes when the tournament plays a
-- third-place match: position 1 of the last round.
loserTarget :: Bool -> Int -> Int -> Int -> Maybe (Int, Int, Side)
loserTarget thirdPlace rounds roundNumber position
  | thirdPlace && rounds >= 2 && roundNumber == rounds - 1 = Just (rounds, 1, sideFor position)
  | otherwise = Nothing

data MatchScore = MatchScore
  { msChicasA :: Int
  , msChicasB :: Int
  , msPointsA :: Maybe Int
  , msPointsB :: Maybe Int
  }
  deriving (Eq, Show)

-- | A match ends when exactly one side reaches the chicas needed to win; the
-- other side holds fewer. Points are an optional record, 0 to 9999.
validateMatchScore :: Int -> MatchScore -> Either Text Side
validateMatchScore chicasToWin score
  | chicasToWin < 1 = Left "The tournament needs at least one chica to win"
  | msChicasA score < 0 || msChicasB score < 0 = Left "Chicas cannot be negative"
  | any outOfRange [msPointsA score, msPointsB score] = Left "Points must be between 0 and 9999"
  | msChicasA score == chicasToWin && msChicasB score < chicasToWin = Right SideA
  | msChicasB score == chicasToWin && msChicasA score < chicasToWin = Right SideB
  | otherwise =
      Left ("Exactly one pair must reach " <> T.pack (show chicasToWin) <> " chicas")
  where
    outOfRange = maybe False (\points -> points < 0 || points > 9999)

-- | What the podium needs to know about a stored match.
data MatchOutcome a = MatchOutcome
  { moRound :: Int
  , moPosition :: Int
  , moThirdPlace :: Bool
  , moBye :: Bool
  , moPairA :: Maybe a
  , moPairB :: Maybe a
  , moWinner :: Maybe a
  }
  deriving (Eq, Show)

data Podium a = Podium
  { podiumChampion :: Maybe a
  , podiumRunnerUp :: Maybe a
  , podiumThird :: Maybe a
  , podiumFourth :: Maybe a
  , podiumSemifinalists :: [a]
  -- ^ Losers of the decided semi-finals, in bracket order.
  }
  deriving (Eq, Show)

loserOf :: Eq a => MatchOutcome a -> Maybe a
loserOf outcome = do
  winner <- moWinner outcome
  if moBye outcome
    then Nothing
    else find (/= winner) [pair | Just pair <- [moPairA outcome, moPairB outcome]]

podiumFrom :: Eq a => Int -> [MatchOutcome a] -> Podium a
podiumFrom rounds outcomes =
  Podium
    { podiumChampion = finalMatch >>= moWinner
    , podiumRunnerUp = finalMatch >>= loserOf
    , podiumThird = thirdMatch >>= moWinner
    , podiumFourth = thirdMatch >>= loserOf
    , podiumSemifinalists =
        [ loser
        | rounds >= 2
        , outcome <- outcomes
        , moRound outcome == rounds - 1
        , not (moThirdPlace outcome)
        , Just loser <- [loserOf outcome]
        ]
    }
  where
    finalMatch = find (\o -> moRound o == rounds && moPosition o == 0 && not (moThirdPlace o)) outcomes
    thirdMatch = find moThirdPlace outcomes

-- | The tournament is over once the final is decided and, when one is played,
-- the third-place match too.
bracketFinished :: [MatchOutcome a] -> Int -> Bool
bracketFinished outcomes rounds =
  any (\o -> moRound o == rounds && moPosition o == 0 && not (moThirdPlace o) && isJust (moWinner o)) outcomes
    && all (isJust . moWinner) (filter moThirdPlace outcomes)

collapseSpaces :: Text -> Text
collapseSpaces = T.unwords . T.words

hasControl :: Text -> Bool
hasControl = T.any (\char -> isControl char && not (isSpace char))

-- | A player's full name: trimmed, inner whitespace collapsed, 2 to 80
-- characters, no control characters.
normalizePersonName :: Text -> Text -> Either Text Text
normalizePersonName label raw
  | hasControl raw = Left (label <> " contains unsupported characters")
  | T.length clean < 2 = Left (label <> " is required")
  | T.length clean > 80 = Left (label <> " must be 80 characters or fewer")
  | otherwise = Right clean
  where
    clean = collapseSpaces raw

-- | Optional pair name, at most 60 characters. Blank means absent.
normalizePairName :: Maybe Text -> Either Text (Maybe Text)
normalizePairName Nothing = Right Nothing
normalizePairName (Just raw)
  | hasControl raw = Left "pairName contains unsupported characters"
  | T.null clean = Right Nothing
  | T.length clean > 60 = Left "pairName must be 60 characters or fewer"
  | otherwise = Right (Just clean)
  where
    clean = collapseSpaces raw

-- | A contact phone is digits with an optional leading plus; spaces, dashes,
-- dots and parentheses typed by the visitor are dropped. 7 to 15 digits.
normalizeContactPhone :: Text -> Either Text Text
normalizeContactPhone raw
  | T.length stripped > 32 = Left "contactPhone is too long"
  | T.any (not . allowed) stripped = Left "contactPhone contains unsupported characters"
  | T.count "+" stripped > (if "+" `T.isPrefixOf` stripped then 1 else 0) =
      Left "contactPhone contains unsupported characters"
  | digitCount < 7 || digitCount > 15 = Left "contactPhone must have 7 to 15 digits"
  | otherwise = Right ((if "+" `T.isPrefixOf` stripped then "+" else "") <> digits)
  where
    stripped = T.strip raw
    allowed char = isAsciiDigit char || char `elem` ['+', '-', ' ', '(', ')', '.']
    digits = T.filter isAsciiDigit stripped
    digitCount = T.length digits

isAsciiDigit :: Char -> Bool
isAsciiDigit char = isDigit char && char <= '9'

-- | The digits two spellings of one Ecuadorian mobile share: +593 99 123 4567
-- and 099 123 4567 both become 0991234567. Other numbers keep their digits.
phoneDedupeDigits :: Text -> Text
phoneDedupeDigits phone =
  case T.stripPrefix "593" digits of
    Just national | T.length national == 9 -> "0" <> national
    _ -> digits
  where
    digits = T.filter isAsciiDigit phone

-- | Optional contact email, lower-cased. Blank means absent.
normalizeContactEmail :: Maybe Text -> Either Text (Maybe Text)
normalizeContactEmail Nothing = Right Nothing
normalizeContactEmail (Just raw)
  | T.null clean = Right Nothing
  | T.length clean > 254 = Left "contactEmail is too long"
  | T.any (\char -> isSpace char || isControl char) clean = Left "contactEmail is not a valid address"
  | otherwise =
      case T.splitOn "@" clean of
        [local, domain]
          | not (T.null local)
          , "." `T.isInfixOf` domain
          , not ("." `T.isPrefixOf` domain)
          , not ("." `T.isSuffixOf` domain) -> Right (Just clean)
        _ -> Left "contactEmail is not a valid address"
  where
    clean = T.toLower (T.strip raw)

-- | Two sign-ups are the same pair when they share the phone and the same two
-- names in either order, ignoring case and spacing.
pairDedupeKey :: Text -> Text -> Text -> Text
pairDedupeKey phone player1 player2 =
  T.intercalate "|" (phoneDedupeDigits phone : sort (map fold [player1, player2]))
  where
    fold = T.toCaseFold . collapseSpaces

-- | What the public sees for a pair: its name, or both players' names.
pairLabel :: Maybe Text -> Text -> Text -> Text
pairLabel (Just name) _ _ | not (T.null (T.strip name)) = T.strip name
pairLabel _ player1 player2 = player1 <> " / " <> player2
