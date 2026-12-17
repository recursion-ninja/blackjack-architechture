{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}

module Main ( main ) where

import Control.Monad (mfilter)
import Control.Monad.State.Class
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List.NonEmpty qualified as NE
import Data.List.NonEmpty (NonEmpty(..))
import Data.Maybe
import DealerT
import Deck (Deck)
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
      -- After a hit the opening play is over, so the opening-only actions
      -- ('DoubleDown', 'Surrender' and 'Split') are no longer legal.
      put $ tabletop {playerHand = (nextHand,bet) :| moreHands, isFirstPlay = False }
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


{- --- --- --- The Whole Game --- --- --- -}


{- |
Play every round of Blackjack, from the opening bet of the first round until
the player leaves the table, and return the dealer and the table as the last
round left them.

The dealer starts with the given 'GameSeed' and deals from the given 'Deck'
exactly as it is: the deck is /not/ shuffled first, so a test can choose the
order of the cards. Once the deck runs out, the dealer reshuffles the discard
pile with its own PRNG, as usual.

The player sits down with the given 'Money' as their bank and is dealt into
the first round at once, so at least one round is always played. As for
'playBlackjack', the bank must hold at least 1, or no bet can be accepted.

Each round is played with 'blackjackGame', and its result is discarded. The
next round starts with the bank the last round left in 'playerBank'.
Settling the round is up to 'blackjackGame': any wager still on the table
when the round ends is not returned to the bank.

After a round, a player with money left is asked 'playAnotherGame'. A player
whose bank is empty cannot place another bet, so they leave the table
without being asked.
-}
gameplayLoop :: Monad m => Player m -> GameSeed -> Deck -> Money -> m (DealerState, Tabletop)
gameplayLoop player seed deck = playRounds dealer0
  where
    -- 'DealerState' is built directly, rather than with 'freshDealer',
    -- because 'freshDealer' would shuffle the deck.
    dealer0 = DealerState
      { dealerPRNG    = seed
      , dealerDeck    = deck
      , dealerDiscard = emptyDiscardPile
      }

    -- Play a round with the dealer and bank as they are, then either play on
    -- with the dealer and bank as the round left them, or stop.
    playRounds dealerState funds = do
      (_, dealerState', table) <- playBlackjack player funds dealerState blackjackGame
      let funds' = playerBank table
      again <- if   funds' < 1
               then pure False -- Nothing left to bet with
               else playAnotherGame player table
      if   again
      then playRounds dealerState' funds'
      else pure (dealerState', table)


{- --- --- --- Entry Point --- --- --- -}


{- |
Play Blackjack at the terminal, starting with a bank of 100, until the player
leaves the table or runs out of money.

'gameplayLoop' plays the whole game. It deals the 'Deck' exactly as it is
given, so a 'freshDealer' shuffles a full deck first, and the game continues
from that dealer's PRNG and shuffled deck.
-}
main :: IO ()
main = do
    -- The only randomness taken from 'IO': one 'Int' to seed the dealer with.
    seed <- seedFrom <$> (randomIO :: IO Int)
    ((), shuffled) <- freshDealer seed (pure ())
    (_, table) <- gameplayLoop consolePlayer (dealerPRNG shuffled) (dealerDeck shuffled) 100
    let Money bank = playerBank table
    putStrLn $ "You leave the table with " <> show bank <> "."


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
