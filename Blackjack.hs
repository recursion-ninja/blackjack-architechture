{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}

module Main ( main ) where

import Control.Monad (mfilter)
import Control.Monad.State.Class
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List.NonEmpty qualified as NE
import Data.List.NonEmpty (NonEmpty(..))
import Data.Maybe
import Agents (playerTurn)
import DealerT
import GamePlayT
import Player
import PlayerAction
import Prelude
import System.IO (hFlush, stdout)
import System.Random (randomIO)
import Tabletop
import Text.Read (readMaybe)

blackjackGame :: Monad m => GamePlayT m ()
blackjackGame = do
  action <- askPlayerAction
  case action of
    Hit        -> resolveHit
    Stand      -> resolveStand
    DoubleDown -> resolveDoubleDown
    Surrender  -> resolveSurrender
    Split      -> resolveSplit
  where
    resolveHit :: Monad m => GamePlayT m ()
    resolveHit = do
      nextCard <- dealer dealsNextCard
      tabletop <- get
      let ((currentHand,bet) :| moreHands) = playerHand tabletop
          nextHand = nextCard `addToHand` currentHand
      put $ tabletop {playerHand = (nextHand,bet) :| moreHands }
      blackjackGame

    resolveSurrender :: Monad m => GamePlayT m ()
    resolveSurrender = do
      tabletop <- get
      let ((_,bet) :| moreHands) = playerHand tabletop
          halfMoney = bet `div` 2
          currBank  = playerBank tabletop
          nextBank  = currBank + halfMoney

      case moreHands of
        []      -> put $ tabletop {playerBank = nextBank }
        (x:xs)  -> do
          put $ tabletop { playerBank = nextBank, playerHand = x:|xs}
          blackjackGame

    -- TODO: Split
    resolveSplit :: Monad m => GamePlayT m ()
    resolveSplit = undefined

    -- TODO: Double Down
    resolveDoubleDown :: Monad m => GamePlayT m ()
    resolveDoubleDown = undefined

    -- TODO: Stand
    resolveStand :: Monad m => GamePlayT m ()
    resolveStand = undefined


{- --- --- --- Entry Point --- --- --- -}


{- |
Play rounds of Blackjack at the terminal until the player chooses to leave.

'whileM_' checks its condition before each round, so the player's answer to
'playAnotherGame' is kept in an 'IORef' for the next check, starting as 'True'
so the first round is always played. The bank and the dealer are carried from
one round to the next in a second 'IORef'.
-}
main :: IO ()
main = do
    -- The only randomness taken from 'IO': one 'Int' to seed the dealer with.
    seed <- seedFrom <$> (randomIO :: IO Int)
    ((), dealerState0) <- freshDealer seed (pure ())
    tableRef  <- newIORef (100, dealerState0)
    playAgain <- newIORef True
    whileM_ (readIORef playAgain) $ do
      (bank, dealerState) <- readIORef tableRef
      (actions, dealerState', table) <- playBlackjack consolePlayer bank dealerState playerTurn
      putStrLn $ "You played: " <> unwords (actionName <$> actions)
      -- Nothing is scored yet, so every round is a push: the wagers come back.
      let bank' = playerBank table + sum (snd <$> playerHand table)
      writeIORef tableRef (bank', dealerState')
      writeIORef playAgain =<< playAnotherGame consolePlayer table


{- --- --- --- A Player at the Terminal --- --- --- -}


{- |
A person playing at the terminal: every question the game asks is put to
them with 'promptWith' or 'promptLine'. Anything but an answer starting with
@y@ or @Y@ to "Play another game?" means they leave the table.
-}
consolePlayer :: Player IO
consolePlayer = Player
  { placeBet = \bank ->
      promptWith (parseBetUpTo bank) $ "Enter your bet (your bank: " <> showMoney bank <> ")"
  , chooseAction = \table -> do
      putStrLn $ "Dealer: " <> show (dealerHand table)
      putStrLn $ "You:    " <> show (fst (NE.head (playerHand table)))
      -- Only offer the actions the game will accept.
      let legal = legalActions table
      mapM_ (putStrLn . ("  " <>) . describeAction) legal
      promptWith (mfilter (`elem` legal) . parsePlayerAction) "What do you do?"
  , playAnotherGame = \_ ->
      isAffirmative <$> promptLine "Play another game? [y/N]"
  }
  where
    showMoney :: Money -> String
    showMoney (Money amount) = show amount

{- |
Read a bet that the bank can cover.
-}
parseBetUpTo :: Money -> String -> Maybe Money
parseBetUpTo bank = mfilter (<= bank) . fmap Money . parseBet


{- --- --- --- Control Flow Utilities --- --- --- -}


{- |
Execute an action repeatedly as long as the given boolean expression
returns True.  The condition is evaluated before the loop body.
Discards results.
-}
whileM_ :: (Monad m) => m Bool -> m a -> m ()
whileM_ p f = go
  where go = do
            x <- p
            if x
            then f >> go
            else return ()

{- |
Ask the player a question and return exactly what they typed.
-}
promptLine :: String -> IO String
promptLine str = do
  putStrLn str
  putStr "[>]: "
  -- 'putStr' does not end the line, so without a flush the "[>]: " would sit
  -- in the output buffer and only appear after the player hits enter.
  hFlush stdout
  getLine

{- |
Ask the player a question, asking again until the given parser accepts the answer.
-}
promptWith :: (String -> Maybe a) -> String -> IO a
promptWith parse str = do
  ref <- newIORef Nothing
  whileM_ (isNothing <$> readIORef ref) $ do
    response <- promptLine str
    case parse response of
      Nothing -> putStrLn "Invalid input, try again"
      -- The IORef holds a 'Maybe a',
      -- so the value must be wrapped in 'Just'.
      Just val -> writeIORef ref (Just val)
  fromJust <$> readIORef ref

{- |
Read a bet: a whole number from 1 up to @maxBound :: Word@.

Reading straight into a 'Word' would wrap negative or huge numbers around
(@-5@ becomes @18446744073709551611@), so read an 'Integer' and check its range.
-}
parseBet :: String -> Maybe Word
parseBet str = do
  n <- readMaybe str :: Maybe Integer
  if n >= 1 && n <= toInteger (maxBound :: Word)
    then Just (fromInteger n)
    else Nothing

isAffirmative :: String -> Bool
isAffirmative = \case
  [] -> False
  'y':_ -> True
  'Y':_ -> True
  _ -> False
