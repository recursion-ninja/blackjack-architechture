{-# LANGUAGE GeneralizedNewtypeDeriving #-}

{- |
Everything on the table during one round of Blackjack: the hands that have
been dealt, the money staked on them, and the player's bank.
-}
module Tabletop
  ( -- * Money
    Money(..)

    -- * Hands
  , HandOfCards()
  , emptyHand
  , addToHand
  , isPair
  , discardHand

    -- * Tabletop
    -- ** Data-type
  , Tabletop(..)
    -- ** Setting and clearing the table
  , openingDeal
  , clearTable
  ) where

import Control.Monad (forM_)
import Data.List.NonEmpty (NonEmpty(..))
import DealerT
import Deck (rank)
import Prelude

{- --- --- --- Data-type: Money --- --- --- -}

{- |
An amount of money: the wager staked on a hand, or the player's bank.
-}
newtype Money = Money Word
  deriving (Eq, Ord, Show, Read, Enum, Num, Real, Integral)

{- --- --- --- Data-type: Hand of Cards --- --- --- -}

{- |
An ordered collection of cards dealt to a Blackjack game participant
-}
newtype HandOfCards = HandOfCards [PlayedCard]

instance Show HandOfCards where

  show (HandOfCards cards) = unwords $ show <$> reverse cards

emptyHand :: HandOfCards
emptyHand = HandOfCards []

addToHand :: PlayedCard -> HandOfCards -> HandOfCards
addToHand card (HandOfCards hand) = HandOfCards $ card : hand

{- |
Whether the hand is exactly two face-up cards of the same rank.
-}
isPair :: HandOfCards -> Bool
isPair (HandOfCards hand) = case hand of
  [FaceUp card1, FaceUp card2] -> rank card1 == rank card2
  _                            -> False

{- |
Hand every card in the hand back to the dealer's discard pile.
-}
discardHand :: Monad m => HandOfCards -> DealerT m ()
discardHand (HandOfCards hand) =
  forM_ hand discardsPlayedCard

{- --- --- --- Data-type: Tabletop --- --- --- -}

{- |
Everything on the table during one round.

The player has at least one hand, and more after a 'PlayerAction.Split', each
with its own wager. 'playerBank' is the money the player has not staked.
-}
data Tabletop = Tabletop {
  playerHand :: NonEmpty (HandOfCards, Money),
  playerBank :: Money,
  dealerHand :: HandOfCards,
  isFirstPlay :: Bool
}

{- |
Take the bet from the bank, then deal two cards each, the dealer's second
card face down.
-}
openingDeal :: Monad m => Money -> Money -> DealerT m Tabletop
openingDeal bank bet = do
  pCard1 <- dealsNextCard
  dCard1 <- dealsNextCard
  pCard2 <- dealsNextCard
  dCard2 <- dealsFaceDown
  pure Tabletop
    { playerHand  = (pCard1 `addToHand` (pCard2 `addToHand` emptyHand), bet) :| []
    , playerBank  = bank - bet
    , dealerHand  = dCard1 `addToHand` (dCard2 `addToHand` emptyHand)
    , isFirstPlay = True
    }

{- |
Return every card on the table to the dealer's discard pile.
-}
clearTable :: Monad m => Tabletop -> DealerT m ()
clearTable table = do
  forM_ (playerHand table) (discardHand . fst)
  discardHand (dealerHand table)
