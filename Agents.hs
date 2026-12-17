{-# LANGUAGE LambdaCase #-}

{- |
Players defined outside "GamePlayT", each getting its decisions a different
way, and a sample round that works with every one of them.
-}
module Agents
  ( -- * A sample round
    playerTurn
    -- * Players
  , scriptedPlayer
  , scriptedPlayerST
  , agentPlayer
    -- * A strategy for an agent
  , hitOnceThenStand
  ) where

import Control.Monad.ST (ST)
import Control.Monad.State.Strict (State, modify, state)
import Data.List.NonEmpty (NonEmpty(..))
import Data.STRef (STRef, readSTRef, writeSTRef)
import DealerT (dealsNextCard)
import GamePlayT
import Player
import PlayerAction
import Prelude
import Tabletop

{- --- --- --- A sample round --- --- --- -}

{- |
Ask for decisions until the hand is over, dealing a card for every 'Hit', and
return the decisions made.

The only constraint is @Monad m@: this one definition is played by every
'Player' below, whatever monad it runs in.
-}
playerTurn :: Monad m => GamePlayT m [PlayerAction]
playerTurn = do
    action <- askPlayerAction
    modify $ \table -> table { isFirstPlay = False }
    case action of
      Hit -> do
        card <- dealer dealsNextCard
        modify $ \table -> table { playerHand = hitFirst card (playerHand table) }
        (action :) <$> playerTurn
      _ -> pure [action]
  where
    hitFirst card ((hand, wager) :| others) =
      (card `addToHand` hand, wager) :| others

{- --- --- --- Players --- --- --- -}

{- |
A player who makes a fixed list of moves, one per question, and always
stakes the same bet.

'Identity' alone cannot remember how far through the list it has got, so the
list that is left is kept as state: @State [PlayerAction]@ is 'Identity' plus
the rest of the script, and 'runState' gives back a pure result.

When the script runs out the player stands, so every round still ends. A move
the game refuses is skipped, because asking again reads the next move.

Asked whether to play another round, the player always says yes, so whatever
runs the rounds must decide for itself when to stop.
-}
scriptedPlayer :: Money -> Player (State [PlayerAction])
scriptedPlayer bet = Player
  { placeBet        = \_ -> pure bet
  , chooseAction    = \_ -> state $ \case
      []              -> (Stand, [])
      action : others -> (action, others)
  , playAnotherGame = const (pure True)
  }

{- |
The same scripted player, keeping its place in the list in an 'STRef'.
-}
scriptedPlayerST :: Money -> STRef s [PlayerAction] -> Player (ST s)
scriptedPlayerST bet ref = Player
  { placeBet        = \_ -> pure bet
  , chooseAction    = \_ -> readSTRef ref >>= \case
      []              -> pure Stand
      action : others -> action <$ writeSTRef ref others
  , playAnotherGame = const (pure True)
  }

{- |
A player whose every decision is computed from what the game shows it: the
bank when betting, the 'Tabletop' when choosing an action, and the
'Tabletop' as the round left it when deciding whether to play another round.

It needs no effects at all, so it works in any monad, 'Identity' included.
The strategy must choose from 'legalActions', because a function asked the
same question gives the same answer, and the game would ask it forever.
-}
agentPlayer
  :: Applicative m
  => (Money -> Money)
  -> (Tabletop -> PlayerAction)
  -> (Tabletop -> Bool)
  -> Player m
agentPlayer bet decide again = Player
  { placeBet        = pure . bet
  , chooseAction    = pure . decide
  , playAnotherGame = pure . again
  }

{- |
A very simple strategy: hit on the first decision, then stand.
-}
hitOnceThenStand :: Tabletop -> PlayerAction
hitOnceThenStand table
  | isFirstPlay table = Hit
  | otherwise         = Stand
