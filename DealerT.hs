{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE LambdaCase #-}

{- |
A monad transformer for shuffling and dealing a 'Deck' of 'Card's.

A 'DealerT' game runs on top of some other monad @m@, so a game can also do
whatever @m@ can do. Lift an action of the underlying monad into the game
with 'lift':

> game :: DealerT IO ()
> game = do
>   card <- dealsNextCard
>   lift $ print card
>   discardsPlayedCard card

A game that only shuffles and deals needs no underlying monad at all. That is
a 'Dealer', which is 'DealerT' on top of 'Identity'. Every action in this
module works for it unchanged, and 'runIdentity' takes out the result:

> runIdentity (freshDealer seed game) :: (a, DealerState)
-}
module DealerT
  ( -- * DiscardPile
    -- ** Data-type
    DiscardPile()
    -- ** Construction
  , emptyDiscardPile
  , addToDiscardPile

    -- * PlayedCard
    -- ** Data-type
  , PlayedCard(FaceUp) -- Only the dealer can put a card face down

    -- * GameSeed
    -- ** Data-type
  , GameSeed() -- Don't export the constructor: a 'GameSeed' is made only by 'seedFrom'
    -- ** Construction
  , seedFrom

    -- * DealerT
    -- ** Data-types
  , DealerT()
  , Dealer
  , DealerState(..)
    -- ** Evaluation
  , freshDealer
  , playedByDealerUsing
    -- ** Actions
  , dealsNextCard
  , dealsFaceDown
  , revealsCard
  , discards
  , discardsPlayedCard
  , reshuffles
  ) where

import Control.Monad (forM_)
import Control.Monad.Random.Class
import Control.Monad.State.Strict
import Data.Functor.Identity (Identity)
import Data.List (unfoldr)
import Data.Set (Set)
import Data.Set qualified as Set
import Deck
import Prelude
import System.Random

{- |
An unordered collection of playing 'Card's temporarily removed from play.
-}
newtype DiscardPile = DiscardPile (Set Card)
  deriving (Eq)

emptyDiscardPile :: DiscardPile
emptyDiscardPile = DiscardPile $ Set.empty

addToDiscardPile :: Card -> DiscardPile -> DiscardPile
addToDiscardPile card (DiscardPile discarded) = DiscardPile $ Set.insert card discarded

{- |
The 'Card's held in a 'DiscardPile'.
-}
discardedCards :: DiscardPile -> Set Card
discardedCards (DiscardPile discarded) = discarded

{- |
A 'Card' on the table, either showing or hidden from the player.

Only 'FaceUp' is exported: a card can be put face down only by the dealer,
with 'dealsFaceDown', and turned face up with 'revealsCard'.
-}
data PlayedCard = FaceUp Card | FaceDown Card

instance Show PlayedCard where
  show (FaceUp card) = show card
  show _ = "??"

{- |
The 'Card' itself, whichever way up it lies.
-}
removeFromPlay :: PlayedCard -> Card
removeFromPlay (FaceUp   card) = card
removeFromPlay (FaceDown card) = card

{- |
The starting point for the dealer's pseudorandom number generator (PRNG).

A 'GameSeed' is itself a PRNG: it has 'RandomGen' and 'SplitGen' instances, so
it can be used anywhere a generator is expected, and it is the generator the
dealer carries in 'dealerPRNG'. The same 'GameSeed' always produces the same
random numbers, so a game started from the same 'GameSeed' shuffles the same
way, which makes games reproducible and testable.

The constructor is not exported; make a 'GameSeed' with 'seedFrom'.
-}
newtype GameSeed = GameSeed StdGen
  deriving (RandomGen, SplitGen) -- Every method is 'StdGen''s own, by 'GeneralizedNewtypeDeriving'

{- |
Smart constructor for a 'GameSeed'.

Any 'Enum' value can seed the generator: it is converted to an 'Int' with
'fromEnum' and passed to 'mkStdGen'. Equal values give equal seeds, and so the
same sequence of random numbers:

> seedFrom (42 :: Int)
> seedFrom 'x'
> seedFrom True
-}
seedFrom :: Enum e => e -> GameSeed
seedFrom = GameSeed . mkStdGen . fromEnum

{- |
A 'Monad' transformer to keep track of a card game.

The 'DealerT' internally stores:
  - A Pseudorandom Number Generator (PRNG)
  - The current 'Deck' of 'Card's
  - The 'DiscardPile'

The state of these three components is automatically tracked and maintained
by the 'DealerT' Monad transformer throughout the game, while the underlying
monad @m@ remains available through 'lift'.
-}
newtype DealerT m a = DealerT (StateT DealerState m a)
  deriving (Functor, Applicative, Monad, MonadState DealerState)

{- |
A card game that can only shuffle and deal: a 'DealerT' with no other effects.
-}
type Dealer = DealerT Identity

instance MonadTrans DealerT where
  lift :: Monad m => m a -> DealerT m a
  lift = DealerT . lift

{- |
When the underlying monad can perform 'IO', so can the game; 'liftIO' saves
writing @'lift' . 'liftIO'@ through however many layers sit beneath the
'DealerT'.
-}
instance MonadIO m => MonadIO (DealerT m) where
  liftIO :: IO a -> DealerT m a
  liftIO = DealerT . liftIO

{- |
Randomness is drawn from the PRNG the 'DealerT' carries, which is replaced by
its successor on every draw. Note that the randomness comes from the game's
own PRNG, not from the underlying monad @m@.
-}
instance Monad m => MonadRandom (DealerT m) where
  getRandom :: Random a => DealerT m a
  getRandom       = withPRNG random

  getRandoms :: Random a => DealerT m [a]
  getRandoms      = withPRNG $ \gen -> let (g1, g2) = splitGen gen in (randoms    g1, g2)

  getRandomR :: Random a => (a, a) -> DealerT m a
  getRandomR  r   = withPRNG (randomR r)

  getRandomRs :: Random a => (a, a) -> DealerT m [a]
  getRandomRs r   = withPRNG $ \gen -> let (g1, g2) = splitGen gen in (randomRs r g1, g2)

{- |
Draw from the PRNG the 'DealerT' carries, putting its successor back in place.

A list of random values needs a generator of its own, so the carried PRNG is
split: one half produces the (lazy, infinite) list, the other is kept.
-}
withPRNG :: Monad m => (GameSeed -> (a, GameSeed)) -> DealerT m a
withPRNG f = do
  dState <- get
  let (x, gen) = f $ dealerPRNG dState
  put $ dState { dealerPRNG = gen }
  pure x

data DealerState
  = DealerState
  { dealerPRNG    :: GameSeed
  , dealerDeck    :: Deck
  , dealerDiscard :: DiscardPile
  }

freshDealer :: Monad m => GameSeed -> DealerT m a -> m (a, DealerState)
freshDealer gen dealer =
  playedByDealerUsing (reshuffles *> dealer) $ DealerState gen fullDeck emptyDiscardPile

playedByDealerUsing :: DealerT m a -> DealerState -> m (a, DealerState)
playedByDealerUsing (DealerT st) = runStateT st

dealOutCard :: Monad m => DealerT m Card
dealOutCard = do
  dState <- get
  case dealFromTop $ dealerDeck dState of
    Just (topCard, otherCards) -> do
      put $ dState { dealerDeck = otherCards }
      pure topCard
    Nothing ->
      if dealerDiscard dState == emptyDiscardPile
      then error "Cannot deal a card! Deck has been exhausted and discard pile is empty."
      else do
        reshuffles
        dealOutCard


{- |
Deal the next card face up, for all to see.
-}
dealsNextCard :: Monad m => DealerT m PlayedCard
dealsNextCard = FaceUp <$> dealOutCard

{- |
Deal the next card face down, hidden from the player.
-}
dealsFaceDown :: Monad m => DealerT m PlayedCard
dealsFaceDown = FaceDown <$> dealOutCard

{- |
The dealer turns a card face up; a card already face up is left as it is.
-}
revealsCard :: Monad m => PlayedCard -> DealerT m PlayedCard
revealsCard = pure . FaceUp . removeFromPlay

discards :: Monad m => Card -> DealerT m ()
discards card = modify' $ \dState ->
  dState { dealerDiscard = addToDiscardPile card $ dealerDiscard dState }

{- |
The dealer takes a card off the table, whichever way up it lies, and puts it
on the discard pile.
-}
discardsPlayedCard :: Monad m => PlayedCard -> DealerT m ()
discardsPlayedCard = discards . removeFromPlay

reshuffles :: Monad m => DealerT m ()
reshuffles = do
  dState0 <- get
  -- Get any cards left in the deck
  let deckCards = unfoldr dealFromTop $ dealerDeck dState0
  -- Toss the cards from the deck into the discard pile
  forM_ deckCards discards
  -- Get the discard pile
  dState1 <- get
  -- Shuffle the discard pile
  newDeck <- shuffleDeck . fromCards . discardedCards $ dealerDiscard dState1
  -- Reset the dealer state with the shuffled deck and empty discard pile
  modify' $ \dState ->
      dState
      { dealerDeck    = newDeck
      , dealerDiscard = emptyDiscardPile
      }
