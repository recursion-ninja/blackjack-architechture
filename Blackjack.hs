{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}

module Main ( main ) where

import Control.Monad (mfilter, unless)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe
import Agents (playerTurn)
import DealerT
import GamePlayT
import Player
import PlayerAction
import Prelude
import System.IO (hFlush, stdout)
import System.Random (getStdGen)
import Tabletop
import Text.Read

{- --- --- --- A Player at the Terminal --- --- --- -}

{- |
A person playing at the terminal: every question the game asks is answered
with 'promptWith'.
-}
consolePlayer :: Player IO
consolePlayer = Player
  { placeBet = \bank ->
      promptWith (parseBetUpTo bank) $ "Enter your bet (your bank: " <> showMoney bank <> ")"
  , chooseAction = \table -> do
      putStrLn $ "Dealer: " <> show (dealerHand table)
      putStrLn $ "You:    " <> show (fst (NonEmpty.head (playerHand table)))
      -- Only offer the actions the game will accept.
      let legal = legalActions table
      mapM_ (putStrLn . ("  " <>) . describeAction) legal
      promptWith (mfilter (`elem` legal) . parsePlayerAction) "What do you do?"
  }

showMoney :: Money -> String
showMoney (Money amount) = show amount

{- |
Read a bet that the bank can cover.
-}
parseBetUpTo :: Money -> String -> Maybe Money
parseBetUpTo bank = mfilter (<= bank) . fmap Money . parseBet

{- --- --- --- Entry Point --- --- --- -}

main :: IO ()
main = do
    seed <- getStdGen
    ((), dealerState) <- freshDealer seed (pure ())
    playRound 100 dealerState
  where
    playRound bank dealerState = do
      (actions, dealerState', table) <- playBlackjack consolePlayer bank dealerState playerTurn
      putStrLn $ "You played: " <> unwords (actionName <$> actions)
      -- Nothing is scored yet, so every round is a push: the wagers come back.
      let bank' = playerBank table + sum (snd <$> playerHand table)
      leave <- isAffirmative <$> prompt "Leave the table?"
      unless leave $ playRound bank' dealerState'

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
Ask the player a question, asking again until the answer can be read as an @a@.
-}
prompt :: Read a => String -> IO a
prompt = promptWith readMaybe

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
