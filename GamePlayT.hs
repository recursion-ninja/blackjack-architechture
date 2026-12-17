{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE InstanceSigs #-}

{- |
A monad transformer to play one round of Blackjack in.

A 'GamePlayT' game runs on top of a 'DealerT', which itself runs on top of
some other monad @m@, and it carries the 'Player' it is playing against:

> GamePlayT m  =  ReaderT (Player m) (StateT Tabletop (DealerT m))

so a round can see and change the 'Tabletop', can ask the dealer to deal and
discard, and can ask the 'Player' for decisions -- all without knowing what
@m@ is, or how the 'Player' comes up with its answers.
-}
module GamePlayT
  ( -- * GamePlayT
    GamePlayT()
    -- ** Evaluation
  , playBlackjack
    -- ** Actions
  , askPlayerAction
  , dealer
  ) where

import Control.Monad.IO.Class (MonadIO(..))
import Control.Monad.Reader (ReaderT, ask, runReaderT)
import Control.Monad.State.Strict (MonadState, StateT, get, runStateT)
import Control.Monad.Trans.Class (MonadTrans(..))
import DealerT
import Player
import PlayerAction
import Prelude
import Tabletop

{- |
A 'Monad' transformer to play one round of Blackjack.

It keeps track of the 'Tabletop' (through 'MonadState'), runs on top of a
'DealerT' for dealing and discarding, asks the 'Player' for decisions
(through 'askPlayerAction'), and makes the underlying monad @m@ available
through 'lift'.

The 'Player' lives in a 'ReaderT' layer that is /not/ exported, so a game can
only reach the player by asking it a question, never by swapping it out.
-}
newtype GamePlayT m a = GamePlayT (ReaderT (Player m) (StateT Tabletop (DealerT m)) a)
  deriving (Functor, Applicative, Monad, MonadState Tabletop)

{- |
'lift' has to pass through all three layers: from @m@ into the 'DealerT',
from there into the 'StateT', and from there into the 'ReaderT'.
-}
instance MonadTrans GamePlayT where
  lift :: Monad m => m a -> GamePlayT m a
  lift = GamePlayT . lift . lift . lift

instance MonadIO m => MonadIO (GamePlayT m) where
  liftIO :: IO a -> GamePlayT m a
  liftIO = GamePlayT . liftIO

{- |
Have the dealer do something during the round, such as deal a card.
-}
dealer :: Monad m => DealerT m a -> GamePlayT m a
dealer = GamePlayT . lift . lift

{- |
Ask the 'Player' what to do next, showing them the table as it stands.

This is the only way a game gets a 'PlayerAction', and it works the same
whatever the 'Player' is. An answer outside 'legalActions' is not accepted:
the 'Player' is simply asked again.
-}
askPlayerAction :: Monad m => GamePlayT m PlayerAction
askPlayerAction = do
  table  <- get
  player <- GamePlayT ask
  action <- lift (chooseAction player table)
  if action `elem` legalActions table
    then pure action
    else askPlayerAction

{- |
Play a round of Blackjack against the given 'Player', who starts with the
given bank, using the dealer in the given 'DealerState'.

The round takes the player's bet, deals the opening cards, plays the game,
and finally discards every hand on the table. The result comes back with the
dealer and the table as the round left them, ready for the next round.

The bank must hold at least 1, or no bet can be accepted.
-}
playBlackjack
  :: Monad m
  => Player m
  -> Money
  -> DealerState
  -> GamePlayT m a
  -> m (a, DealerState, Tabletop)
playBlackjack player bank dealer0 (GamePlayT game) = do
    bet <- askBet
    (table0, dealer1) <- openingDeal bank bet `playedByDealerUsing` dealer0
    ((result, table1), dealer2) <-
      runStateT (runReaderT game player) table0 `playedByDealerUsing` dealer1
    ((), dealer3) <- clearTable table1 `playedByDealerUsing` dealer2
    pure (result, dealer3, table1)
  where
    askBet = do
      bet <- placeBet player bank
      if bet >= 1 && bet <= bank then pure bet else askBet
