module CardDeck
  ( Suit(..), Rank (..), Card (..), Deck, Hand, Trick, PlayerID(..), fullDeck, drawCard) where

import Data.List (maximumBy, partition)
import Data.Ord (comparing)


data Suit = Spades | Hearts | Diamonds | Clubs
  deriving (Eq, Ord, Enum, Bounded, Show)

data Rank = 
  Two | Three | Four | Five | Six | Seven | Eight | Nine | Ten
  | Jack | Queen | King | Ace
  deriving (Eq, Ord, Enum, Bounded, Show)

data Card = Card { suit :: Suit, rank :: Rank }
  deriving (Eq, Ord)

instance Show Card where
  show (Card s r) = show r ++ " of " ++ show s

data PlayerID = P1 | P2 | P3 | P4 
  deriving (Eq, Ord, Enum, Bounded, Show)


type Hand = [Card]
type Trick = [(PlayerID, Card)]
type Deck = [Card]

fullDeck :: [Card]
fullDeck = [Card s r | s <- [minBound .. maxBound], r <- [minBound .. maxBound]]

drawCard :: Deck -> Maybe (Card, Deck)
drawCard [] = Nothing
drawCard (c:cs) = Just (c, cs)

-- -- Same returns true if two suits are the same
-- sameSuit :: Suit -> Suit -> Bool
-- sameSuit Spades Spades = True
-- sameSuit Hearts Hearts = True
-- sameSuit Diamonds Diamonds = True
-- sameSuit Clubs Clubs = True
-- sameSuit _ _ = False



-- -------- Bridge -------------

-- -- bridges bids order suits Spaces > Hearts > Diamonds > Clubs

-- data Bid = Bid Int (Maybe Suit)

-- -- 
-- bigger :: Suit -> Suit -> Bool
-- bigger x y
--   |same x y = False
--   |same x Spades = True
--   |same y Spades = False
--   |same x Hearts = True
--   |same y Hearts = False
--   |same x Diamonds = True
--   |otherwise = False


-- -- Compares bridge bids, returns true if 
--   -- it is for more tricks, or the same number of tricks but a higher suit
-- outbids :: Bid -> Bid -> Bool
-- outbids (Bid n1 s1) (Bid n2 s2) 
--     | n1 > n2   = True
--     | n1 < n2   = False
-- outbids (Bid _ Nothing) (Bid _ Nothing) = False
-- outbids (Bid _ Nothing) (Bid _ (Just _)) = True
-- outbids (Bid _ (Just _)) (Bid _ Nothing) = False
-- outbids (Bid _ (Just s1)) (Bid _ (Just s2)) = bigger s1 s2 