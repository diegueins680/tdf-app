{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
module TDF.EventTournamentBracketSpec (spec) where

import Data.List (nub, sort)
import Data.Maybe (catMaybes, isJust, isNothing)
import Data.Word (Word64)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck

import TDF.Events.TournamentBracket

-- EVT-TOURNAMENT-001: the pure rules of the pairs tournament.
spec :: Spec
spec = describe "event-tournament-bracket (EVT-TOURNAMENT-001)" $ do
  describe "bracket size and seeding" $ do
    it "uses the smallest power of two that holds every pair" $
      map bracketSize [2, 3, 4, 5, 8, 9, 16, 17, 256] `shouldBe` [2, 4, 4, 8, 8, 16, 16, 32, 256]

    it "counts the rounds of a bracket" $
      map roundCount [2, 4, 8, 16, 256] `shouldBe` [1, 2, 3, 4, 8]

    it "places seeds so the two best can only meet in the final" $ do
      seedOrder 2 `shouldBe` [1, 2]
      seedOrder 4 `shouldBe` [1, 4, 2, 3]
      seedOrder 8 `shouldBe` [1, 8, 4, 5, 2, 7, 3, 6]

    prop "every first-round match joins seeds that add up to size + 1" $
      forAll (elements [2, 4, 8, 16, 32, 64, 128, 256]) $ \size ->
        let order = seedOrder size
            sums = [a + b | (a, b) <- pairs order]
        in sort order === [1 .. size] .&&. all (== size + 1) sums

  describe "reproducible shuffle" $ do
    prop "is a permutation of its input" $ \seed (items :: [Int]) ->
      sort (shuffleWithSeed seed items) === sort items

    prop "gives the same order for the same seed" $ \seed (items :: [Int]) ->
      shuffleWithSeed seed items === shuffleWithSeed seed items

    it "keeps a fixed order for a stored seed across releases" $
      shuffleWithSeed 20261205 [1 .. 8 :: Int] `shouldBe` [4, 7, 1, 6, 2, 3, 5, 8]

    it "depends on the seed" $
      length (nub [shuffleWithSeed seed [1 .. 12 :: Int] | seed <- [1 .. 20]]) `shouldSatisfy` (> 15)

  describe "planBracket" $ do
    it "refuses fewer than two pairs and more than 256" $ do
      planBracket False 1 ([] :: [Int]) `shouldSatisfy` isLeft
      planBracket False 1 [1 :: Int] `shouldSatisfy` isLeft
      planBracket False 1 [1 .. 257 :: Int] `shouldSatisfy` isLeft

    it "draws two pairs as one final without byes" $ do
      let plan = planOf True 7 [10, 20 :: Int]
      bpRounds plan `shouldBe` 1
      bpThirdPlace plan `shouldBe` False
      map pmBye (bpMatches plan) `shouldBe` [False]
      sort (catMaybes (concatMap sides (bpMatches plan))) `shouldBe` [10, 20]

    it "gives three pairs one bye whose pair waits in the final" $ do
      let plan = planOf True 3 [1, 2, 3 :: Int]
          firstRound = filter ((== 1) . pmRound) (bpMatches plan)
          [byeMatch] = filter pmBye firstRound
          [final] = filter ((== 2) . pmRound) (bpMatches plan)
      bpSize plan `shouldBe` 4
      bpThirdPlace plan `shouldBe` False
      pmWinner byeMatch `shouldBe` pmPairA byeMatch
      pmPairA final `shouldBe` pmPairA byeMatch
      pmPairB final `shouldBe` Nothing

    it "adds a third-place match from four pairs on, in the last round" $ do
      let plan = planOf True 3 [1 .. 4 :: Int]
          third = filter pmThirdPlace (bpMatches plan)
      bpThirdPlace plan `shouldBe` True
      map (\m -> (pmRound m, pmPosition m)) third `shouldBe` [(2, 1)]
      let without = planOf False 3 [1 .. 4 :: Int]
      filter pmThirdPlace (bpMatches without) `shouldBe` []

    prop "places every pair exactly once in the first round" $ \seed ->
      forAll (chooseInt (2, 64)) $ \count ->
        let plan = planOf False seed [1 .. count]
            firstRound = filter ((== 1) . pmRound) (bpMatches plan)
        in sort (catMaybes (concatMap sides firstRound)) === [1 .. count]

    prop "never pairs two byes and gives exactly size - pairs byes" $ \seed ->
      forAll (chooseInt (2, 64)) $ \count ->
        let plan = planOf False seed [1 .. count]
            firstRound = filter ((== 1) . pmRound) (bpMatches plan)
        in conjoin
             [ counterexample "a first-round match without any pair" $
                 all (isJust . pmPairA) firstRound
             , length (filter pmBye firstRound) === bpSize plan - count
             , counterexample "a bye is a match with one pair that already advanced" $
                 all (\m -> pmBye m == isNothing (pmPairB m) && (not (pmBye m) || pmWinner m == pmPairA m)) firstRound
             ]

    prop "has size - 1 bracket matches spread over the rounds" $ \seed ->
      forAll (chooseInt (2, 64)) $ \count ->
        let plan = planOf False seed [1 .. count]
            perRound r = length (filter ((== r) . pmRound) (bpMatches plan))
        in conjoin
             [ length (bpMatches plan) === bpSize plan - 1
             , map perRound [1 .. bpRounds plan] === [bpSize plan `div` (2 ^ r) | r <- [1 .. bpRounds plan]]
             ]

    prop "puts each bye's pair in the second-round slot its match feeds" $ \seed ->
      forAll (chooseInt (3, 64)) $ \count ->
        let plan = planOf False seed [1 .. count]
            matchAt r p = head [m | m <- bpMatches plan, pmRound m == r, pmPosition m == p, not (pmThirdPlace m)]
            fed m = case winnerTarget (bpRounds plan) 1 (pmPosition m) of
              Just (r, p, SideA) -> pmPairA (matchAt r p)
              Just (r, p, SideB) -> pmPairB (matchAt r p)
              Nothing -> Nothing
            firstRound = filter ((== 1) . pmRound) (bpMatches plan)
        in conjoin [ fed m === (if pmBye m then pmPairA m else Nothing) | m <- firstRound ]

    prop "is reproduced by the same seed and pairs" $ \seed ->
      forAll (chooseInt (2, 40)) $ \count ->
        planBracket True seed [1 .. count] === planBracket True (seed :: Word64) [1 .. count :: Int]

  describe "advancement" $ do
    it "sends winners to the next round, alternating sides" $ do
      winnerTarget 3 1 0 `shouldBe` Just (2, 0, SideA)
      winnerTarget 3 1 1 `shouldBe` Just (2, 0, SideB)
      winnerTarget 3 1 2 `shouldBe` Just (2, 1, SideA)
      winnerTarget 3 2 1 `shouldBe` Just (3, 0, SideB)
      winnerTarget 3 3 0 `shouldBe` Nothing
      winnerTarget 3 3 1 `shouldBe` Nothing

    it "sends semi-final losers to the third-place match only when one is played" $ do
      loserTarget True 3 2 0 `shouldBe` Just (3, 1, SideA)
      loserTarget True 3 2 1 `shouldBe` Just (3, 1, SideB)
      loserTarget True 3 1 0 `shouldBe` Nothing
      loserTarget True 3 3 0 `shouldBe` Nothing
      loserTarget False 3 2 0 `shouldBe` Nothing
      loserTarget True 1 0 0 `shouldBe` Nothing

    prop "two matches never feed the same slot" $
      forAll (elements [1 .. 8]) $ \rounds ->
        let targets = [ winnerTarget rounds r p | r <- [1 .. rounds - 1], p <- [0 .. 2 ^ (rounds - r) - 1] ]
        in length (nub targets) === length targets

  describe "validateMatchScore" $ do
    it "accepts exactly one pair reaching the chicas to win" $ do
      validateMatchScore 2 (MatchScore 2 0 Nothing Nothing) `shouldBe` Right SideA
      validateMatchScore 2 (MatchScore 1 2 (Just 78) (Just 80)) `shouldBe` Right SideB
      validateMatchScore 1 (MatchScore 1 0 Nothing Nothing) `shouldBe` Right SideA

    it "refuses ties, unfinished matches, overshoots and bad points" $ do
      validateMatchScore 2 (MatchScore 2 2 Nothing Nothing) `shouldSatisfy` isLeft
      validateMatchScore 2 (MatchScore 1 1 Nothing Nothing) `shouldSatisfy` isLeft
      validateMatchScore 2 (MatchScore 1 0 Nothing Nothing) `shouldSatisfy` isLeft
      validateMatchScore 2 (MatchScore 3 1 Nothing Nothing) `shouldSatisfy` isLeft
      validateMatchScore 2 (MatchScore 2 (-1) Nothing Nothing) `shouldSatisfy` isLeft
      validateMatchScore 2 (MatchScore 2 0 (Just (-1)) Nothing) `shouldSatisfy` isLeft
      validateMatchScore 2 (MatchScore 2 0 Nothing (Just 10000)) `shouldSatisfy` isLeft
      validateMatchScore 0 (MatchScore 0 0 Nothing Nothing) `shouldSatisfy` isLeft

    prop "a valid score has one winner holding exactly the chicas to win" $
      forAll (chooseInt (1, 5)) $ \needed ->
        forAll ((,) <$> chooseInt (-1, 6) <*> chooseInt (-1, 6)) $ \(a, b) ->
          case validateMatchScore needed (MatchScore a b Nothing Nothing) of
            Right SideA -> a === needed .&&. counterexample "loser below" (b < needed && b >= 0)
            Right SideB -> b === needed .&&. counterexample "loser below" (a < needed && a >= 0)
            Left _ -> counterexample "refused a decided score"
              (not ((a == needed && b >= 0 && b < needed) || (b == needed && a >= 0 && a < needed)))

  describe "podium" $ do
    let outcome r p third a b w = MatchOutcome r p third False (Just a) (Just b) w
        semis = [outcome 1 0 False 1 2 (Just 1), outcome 1 1 False 3 4 (Just (4 :: Int))]
    it "is empty until matches are decided" $
      podiumFrom 2 (map (\o -> o { moWinner = Nothing }) semis ++ [MatchOutcome 2 0 False False Nothing Nothing Nothing])
        `shouldBe` Podium Nothing Nothing Nothing Nothing []

    it "names champion, runner-up and both semi-finalists" $ do
      let podium = podiumFrom 2 (semis ++ [outcome 2 0 False 1 4 (Just 4)])
      podium `shouldBe` Podium (Just 4) (Just 1) Nothing Nothing [2, 3]

    it "names third and fourth when the third-place match was played" $ do
      let podium = podiumFrom 2 (semis ++ [outcome 2 0 False 1 4 (Just 4), outcome 2 1 True 2 3 (Just 3)])
      (podiumThird podium, podiumFourth podium) `shouldBe` (Just 3, Just 2)

    it "gives a bye no loser" $
      podiumSemifinalists (podiumFrom 2
        [ MatchOutcome 1 0 False True (Just (1 :: Int)) Nothing (Just 1)
        , outcome 1 1 False 2 3 (Just 2) ]) `shouldBe` [3]

    it "finishes with the final, and with the third-place match when one exists" $ do
      let final = outcome 2 0 False 1 4 (Just 4)
          third w = outcome 2 1 True 2 3 w
      bracketFinished (semis ++ [final]) 2 `shouldBe` True
      bracketFinished (semis ++ [final { moWinner = Nothing }]) 2 `shouldBe` False
      bracketFinished (semis ++ [final, third Nothing]) 2 `shouldBe` False
      bracketFinished (semis ++ [final, third (Just 2)]) 2 `shouldBe` True

  describe "sign-up normalisation" $ do
    it "trims and collapses names and bounds their length" $ do
      normalizePersonName "player1Name" "  María   José  Pérez " `shouldBe` Right "María José Pérez"
      normalizePersonName "player1Name" " a " `shouldSatisfy` isLeft
      normalizePersonName "player1Name" (mconcat (replicate 81 "a")) `shouldSatisfy` isLeft
      normalizePersonName "player1Name" "Ana\0Luz" `shouldSatisfy` isLeft

    it "treats a blank pair name as absent" $ do
      normalizePairName Nothing `shouldBe` Right Nothing
      normalizePairName (Just "   ") `shouldBe` Right Nothing
      normalizePairName (Just " Los  Compadres ") `shouldBe` Right (Just "Los Compadres")
      normalizePairName (Just (mconcat (replicate 61 "x"))) `shouldSatisfy` isLeft

    it "keeps phone digits and an optional leading plus" $ do
      normalizeContactPhone " +593 99 123-4567 " `shouldBe` Right "+593991234567"
      normalizeContactPhone "(099) 123.4567" `shouldBe` Right "0991234567"
      normalizeContactPhone "" `shouldSatisfy` isLeft
      normalizeContactPhone "12345" `shouldSatisfy` isLeft
      normalizeContactPhone "0991234567890123" `shouldSatisfy` isLeft
      normalizeContactPhone "099123456x" `shouldSatisfy` isLeft
      normalizeContactPhone "099+1234567" `shouldSatisfy` isLeft

    it "validates and lower-cases the optional email" $ do
      normalizeContactEmail Nothing `shouldBe` Right Nothing
      normalizeContactEmail (Just "  ") `shouldBe` Right Nothing
      normalizeContactEmail (Just " Ana@Example.COM ") `shouldBe` Right (Just "ana@example.com")
      normalizeContactEmail (Just "ana@example") `shouldSatisfy` isLeft
      normalizeContactEmail (Just "ana example@x.com") `shouldSatisfy` isLeft
      normalizeContactEmail (Just "@x.com") `shouldSatisfy` isLeft

    it "recognises the same pair whatever the order, case or phone spelling" $ do
      let key = pairDedupeKey "+593991234567" "Ana Pérez" "Luis Mora"
      pairDedupeKey "0991234567" "luis  mora" "ANA PÉREZ" `shouldBe` key
      pairDedupeKey "0991234568" "Ana Pérez" "Luis Mora" `shouldNotBe` key
      pairDedupeKey "0991234567" "Ana Pérez" "Luisa Mora" `shouldNotBe` key

    it "labels a pair by its name or by both players" $ do
      pairLabel (Just "Los Compadres") "Ana" "Luis" `shouldBe` "Los Compadres"
      pairLabel Nothing "Ana Pérez" "Luis Mora" `shouldBe` "Ana Pérez / Luis Mora"
      pairLabel (Just "  ") "Ana" "Luis" `shouldBe` "Ana / Luis"
  where
    planOf third seed items = either (error . show) id (planBracket third seed items)
    pairs (a : b : rest) = (a, b) : pairs rest
    pairs _ = []
    sides match = [pmPairA match, pmPairB match]
    isLeft = either (const True) (const False)
