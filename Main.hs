module Main where

import Prelude
import Data.List
import CardDeck
import Hearts
import System.IO (hFlush, stdout)
import Data.Time.Clock (getCurrentTime, utctDayTime, diffTimeToPicoseconds)
import Data.Ord
import Text.Read (readMaybe)
import Data.Maybe

data PassDir = PassLeft | PassRight | PassAcross | Keep
  deriving (Eq, Show)


--shuffling & dealing

randomInts :: Int -> [Int]
randomInts = tail . iterate (\x -> (x * 1103515245 + 12345) `mod` 2147483648)

shuffle :: Int -> [a] -> [a]
shuffle seed xs = map snd (sortOn fst (zip (randomInts seed) xs))

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = let (a, b) = splitAt n xs in a : chunksOf n b

dealHands :: Deck -> [(PlayerID, Hand)]
dealHands deck = zip [P1 ..] (map sort (chunksOf 13 deck))

nextPlayer :: PlayerID -> PlayerID
nextPlayer p = if p == maxBound then minBound else succ p

--choosing cards

--bot plays the lowest legal card
botChoose :: Bool -> Bool -> Trick -> Hand -> Card
botChoose first broken trick hand = 
  case filter (isValidMove first broken trick hand) hand of
    [] -> error "bot has no legal move"
    legal -> minimumBy (comparing rank) legal

--you pick a card by number
youChoose :: Bool -> Bool -> Trick -> Hand -> IO Card
youChoose first broken trick hand = do
  putStrLn ("On the table: " ++ show [(p, c) | (p, c) <- trick])
  putStr ("Your hand: " ++ unwords [show i ++ ") " ++ show c | (i, c) <- zip [ 1 :: Int ..] hand])
  putStr "\n Pick a card number: "
  hFlush stdout
  line <- getLine
  case readMaybe line of
    Just i
      | i >= 1, i <= length hand
      , isValidMove first broken trick hand (hand !! (i - 1)) -> return (hand !! (i -1))
    _ -> putStrLn "Invalid move, try again." >> youChoose first broken trick hand

--pass the cards
passDirForRound :: Int -> PassDir
passDirForRound r = case r `mod` 4 of
  0 -> PassLeft
  1 -> PassRight
  2 -> PassAcross
  _ -> Keep

passTo :: PassDir -> PlayerID -> PlayerID
passTo PassLeft p = nextPlayer p
passTo PassRight p = nextPlayer (nextPlayer (nextPlayer p))
passTo PassAcross p = nextPlayer (nextPlayer p)
passTo Keep p = p

pickThreeBot :: Hand -> [Card]
pickThreeBot hand = take 3 (sortOn (\c -> (Down (cardPoints c), Down (rank c))) hand)

pickThreeYou :: Hand -> IO [Card]
pickThreeYou hand = go 3 []
  where
    go 0 chosen = return (reverse chosen)
    go k chosen = do
      let remaining = filter (`notElem` chosen) hand
      putStrLn ("Choose " ++ show k ++ " more cards(s) to pass")
      putStrLn ("Available: " ++ unwords [show i ++ ") " ++ show c | (i, c) <- zip [1 :: Int ..] remaining])
      putStr "Card number: "
      hFlush stdout
      line <- getLine
      case readMaybe line of 
        Just i | i >= 1, i <= length remaining ->
          go (k -1) (remaining !! (i -1) : chosen)
        _ -> putStrLn "Invalid Choice, try again." >> go k chosen

applyPass :: PassDir -> [(PlayerID, [Card])] -> [(PlayerID, Hand)] -> [(PlayerID, Hand)]
applyPass Keep _ hs = hs
applyPass dir chosenByPlayer hs = 
  [(p, sort (remaining ++ incoming))
  | (p, h) <- hs
  , let outgoing = fromMaybe [] (lookup p chosenByPlayer)
        remaining = filter (`notElem` outgoing) h
        incoming = concat [cs | (sender, cs) <- chosenByPlayer, passTo dir sender == p]]

-- one trick
playTrick :: GameState -> IO GameState
playTrick gs = go (turn gs)(4 :: Int) gs {currentTrick = []}
  where
    go _ 0 st = finishTrick st
    go p n st = do
      let hand = fromMaybe [] (lookup p (hands st))
          isFirst = trickNumber st == 1
      card <- if p == P1
                then youChoose isFirst (heartsBroken st) (currentTrick st) hand
                else return (botChoose isFirst (heartsBroken st) (currentTrick st) hand)
      putStrLn (show p ++ " plays " ++ show card)
      let st' = st
            { hands = [(q, if q == p then delete card h else h) | (q, h) <- hands st]
            ,currentTrick = currentTrick st ++ [(p, card)]
            , heartsBroken = heartsBroken st || suit card == Hearts
            }
      go (nextPlayer p) (n -1) st'

    finishTrick st = do
      let w = trickWinner (currentTrick st)
          pile = map snd (currentTrick st)
      putStrLn (show w ++ " wins the trick \n")
      return st
        { wonTricks = [(q, if q == w then pile ++ cs else cs) | (q, cs) <- wonTricks st] 
        , currentTrick = []
        , turn = w
        , trickNumber = trickNumber st + 1
        }

-- round and whole game
newRound :: Int -> [(PlayerID, Int)] -> IO GameState
newRound roundNum scores = do
  now <- getCurrentTime
  let ps = diffTimeToPicoseconds (utctDayTime now)
      seed = fromIntegral (ps `mod` 2147483647)
      hs0 = dealHands (shuffle seed fullDeck)
      dir = passDirForRound roundNum
  hs <- if dir == Keep
    then return hs0
    else do
      putStrLn ("Passing 3 cards: " ++ show dir)
      chosen <- mapM (\(p, h) -> do
        cs <- if p == P1 then pickThreeYou h else return (pickThreeBot h)
        return (p, cs)) hs0
      let hsAfterPass = applyPass dir chosen hs0
          receivedByP1 = concat [cs | (sender, cs) <- chosen, passTo dir sender == P1]
      putStrLn ("You received: " ++ unwords (map show receivedByP1))
      return hsAfterPass
  let starter = fromMaybe P1 (listToMaybe [p | (p, h) <- hs, Card Clubs Two `elem` h])
  return GameState
    { hands = hs
    , currentTrick = []
    , wonTricks = [(p, []) | p <- [P1 ..]]
    , totalScores = scores
    , heartsBroken = False
    , turn = starter
    , trickNumber = 1
    }

  
playRound :: GameState -> IO GameState
playRound gs
  | trickNumber gs > 13 = return gs
  | otherwise = playTrick gs >>= playRound

gameLoop :: Int -> [(PlayerID, Int)] -> IO ()
gameLoop roundNum scores = do
  gs <- newRound roundNum scores >>= playRound
  let roundScores = scoreRound (wonTricks gs)
      newTotals = [(p, s + fromMaybe 0 (lookup p roundScores)) | (p, s) <- scores]
  putStrLn ("Round over. Totals: " ++ show newTotals)
  if any ((>= 100) . snd) newTotals
    then putStrLn ("Game over! Winner: " ++ show (fst (minimumBy (comparing snd) newTotals)))
    else gameLoop (roundNum + 1) newTotals

main:: IO ()
main = gameLoop 0 [(p, 0) | p <- [P1 ..]]