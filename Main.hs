module Main where

import CardDeck
import Hearts
import GHC.IO.FD (stdout)

--shuffling & dealing

randomInts :: Int -> [Int]
randomInts = tail . iterate (\x -> (x * 1103515245 + 12345) 'mod' 2147483648)

shuffle :: Int -> [a] -> [a]
shuffle seed xs = map snd (sortOne fst (zip (randomInts seed) xs))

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
  putStr ("Your hand: " ++ unwords [show i ++ ")" ++ show c | (i, c) <- zip [ 1 :: Int ..] hand])
  putStr "Pick a card number: "
  hFlush stdout
  line <- getLine
  case readMaybe line of
    Just i
      | i >= 1, i <= length hand
      , isValidMove first broken trick hand (hand !! (i - 1)) -> return (hand !! (i -1))
    _ -> putStrLn "Invalid move, try again." >> youChoose first broken trick hand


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
                else reutrn (botChoose isFirst (heartsBroken st) (currentTrick st) hand)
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
        , trickNumbers = trickNumbers st + 1
        }

-- round and whole game
newRound :: [(PlayerID, Int)] -> IO GameState
newRound scores = do
  t <- getCPUTime
  let hs = dealHands (shuffle (fromIntegral ( t 'mod' 2147483647)) fullDeck)
      starter = head [p | (p,h) <- hs, Card Clubs Two 'elem' h]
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

gameLoop :: [(PlayerID, Int)] -> IO ()
gameLoop scores = do
  gs <- newRound scores >>= playRound
  let roundScores = scoreRound (wonTricks gs)
    newTotals = [(p, s + fromMaybe - (lookup p roundSCores )) | (p, s) <- scores]
  putStrLn ("Round over. Totals: " ++ shwo newTotals)
  if any ((>= 100) . snd) newTotals
    then putStrLn ("Game over! Winner: " ++ show (fst (minimumBy (comparing snd) newTotals)))
    else gameLoop newTotals

main:: IO ()
main = gameLoop [(p, 0) | p <- [P1 ..]]