{-# LANGUAGE ImportQualifiedPost #-}

{- |
The player at the table, as seen by the game: someone who is asked questions
and answers them.

The game never decides /how/ the player answers. It is handed a 'Player' and
calls its functions, in whatever monad @m@ the 'Player' runs in: a person at
a terminal ('IO'), a fixed script of moves (@State [PlayerAction]@ or
@ST s@), or a strategy that looks at the table and computes a move (any @m@).
See "Agents" for examples.
-}
module Player
  ( -- * Player
    Player(..)
    -- * Rules
  , legalActions
  ) where

import Data.List.NonEmpty qualified as NonEmpty
import PlayerAction
import Prelude
import Tabletop

{- |
Everything the game needs to ask of the player, as a record of functions.

Each function is told what it needs to answer correctly, so a well-behaved
'Player' never gives an answer the game must refuse.
-}
data Player m = Player
  { placeBet        :: Money -> m Money
    -- ^ Given the player's bank, how much to stake on the round.
    -- The game asks again unless the answer is from 1 up to the bank.
  , chooseAction    :: Tabletop -> m PlayerAction
    -- ^ Given the table, what to do with the hand being played.
    -- The game asks again unless the answer is one of the 'legalActions'.
  , playAnotherGame :: Tabletop -> m Bool
    -- ^ Given the table as the round left it, whether to stay for another
    -- round: 'True' to play again, 'False' to leave the table.
  }

{- |
The actions the rules allow on the given table.

'Split' also needs the hand being played (the first in 'playerHand') to be
a pair.
-}
legalActions :: Tabletop -> [PlayerAction]
legalActions table = filter allowed allPlayerActions
  where
    allowed action = case availability action of
      AnyTime         -> True
      OpeningOnly     -> isFirstPlay table
      OpeningPairOnly -> isFirstPlay table && isPair (fst (NonEmpty.head (playerHand table)))
