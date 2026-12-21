module Hearts where

import CardDeck
import Data.List (maximumBy)
import Data.Ord (comparing)

isValidMove :: Bool -> Bool -> Trick -> Hand -> Card -> Bool
isValidMove isFirstTrick heartsBroken trick hand card
  | card `notElem` hand = False
  | isFirstTrick && null trick = card == Card Clubs Two
  | isFirstTrick && isPointCard card = any (not . isPointCard) hand == False
  | null trick = -- lead new trick
      suit card /= Hearts || heartsBroken || all ((== Hearts) . suit) hand
  | otherwise = --follow trick
      let ledSuit = suit . snd . head $ trick
          hasLedSuit = any ((== ledSuit) . suit) hand
      in not hasLedSuit || suit card == ledSuit

isPointCard :: Card -> Bool
isPointCard (Card Hearts _) = True
isPointCard (Card Spades Queen) = True
isPointCard _ = False

cardPoints :: Card -> Int
cardPoints (Card Hearts _ ) = 1
cardPoints (Card Spades Queen) = 13
cardPoints _ = 0

trickWinner :: Trick -> PlayerID
trickWinner [] = error "Empty Trick"
trickWinner trick@((_, firstCard): _) = 
  let ledSuit = suit firstCard
      followLead = filter ((== ledSuit). suit . snd) trick
  in fst $ maximumBy (comparing (rank . snd)) followLead

scoreRound :: [(PlayerID, [Card])] -> [(PlayerID, Int)]
scoreRound wonCards = 
  let rawScores = [(p, sum (map cardPoints cards)) | (p, cards) <- wonCards]
      takeEmAll = filter ((==26) . snd ) rawScores
    in case takeEmAll of 
        [(player, _)] -> [(p, if p == player then 0 else 26) | (p, _) <- rawScores]
        _ -> rawScores

data GameState = GameState {
  hands :: [(PlayerID, Hand)],
  currentTrick :: Trick,
  wonTricks :: [(PlayerID, [Card])],
  totalScores :: [(PlayerID, Int)],
  heartsBroken :: Bool,
  turn :: PlayerID,
  trickNumber :: Int
  } deriving (Show)

