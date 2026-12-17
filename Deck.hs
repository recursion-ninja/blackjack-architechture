{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE Safe #-}

module Deck
  ( -- * Deck
    -- ** Data-types
    Deck() -- Don't allow arbitrary deck edits, only the exported functions can edit a deck
  , Card() -- Don't export the constructor so others cannot make cards
  , Rank() -- Export only the types: values come from the queries below
  , Suit()
    -- ** Construction
  , fullDeck
  , fromCards
    -- ** Deconstruction
  , dealFromTop
  , dealFromBottom
    -- ** Queries
  , rank
  , suit
    -- ** Permutation
  , shuffleDeck
  ) where

import Control.Monad (forM, forM_)
import Control.Monad.Random.Class
import Data.Array (Array)
import Data.Array.ST (newListArray, readArray, runSTArray, writeArray)
import Data.Foldable (toList)
import Data.Sequence (Seq (..))
import Data.Sequence qualified as Seq
import Data.Word (Word8)
import Prelude

{- |
An ordered collection of playing 'Card's.
-}
newtype Deck = Deck (Seq Card)
  deriving (Eq, Ord)

{- |
A complete 'Deck' of 52 playing 'Card's.
-}
fullDeck :: Deck
fullDeck = fromCards
  [ Card r s
  | s <- [ minBound .. maxBound ]
  , r <- [ minBound .. maxBound ]
  ]

{- |
Construct a 'Deck' from a collection of 'Card's.
-}
fromCards :: Foldable t => t Card -> Deck
fromCards = Deck . Seq.fromList . toList

{- |
Remove the top 'Card' from the 'Deck', returning the top 'Card' and the smaller 'Deck'.
-}
dealFromTop :: Deck -> Maybe (Card, Deck)
dealFromTop (Deck cards) = case cards of
  Seq.Empty             -> Nothing
  topCard :<| moreCards -> Just (topCard, Deck moreCards)

{- |
Remove the bottom 'Card' from the 'Deck', returning the bottom 'Card' and the smaller 'Deck'.
-}
dealFromBottom :: Deck -> Maybe (Card, Deck)
dealFromBottom (Deck cards) = case cards of
  Seq.Empty             -> Nothing
  moreCards :|> botCard -> Just (botCard, Deck moreCards)


{- |
Shuffle a 'Deck' of 'Card's in a 'Random' monadic context.
-}
shuffleDeck :: MonadRandom m => Deck -> m Deck
shuffleDeck (Deck cards) = do
    let xs = toList cards
        n  = toEnum $ length xs
    -- Draw the Fisher-Yates swap targets, one for each card but the last.
    rands <- forM [ 0 .. n - 2 ] $ \i -> getRandomR (i, n - 1)
    pure . fromCards $ applySwaps n xs rands

{- |
Apply a sequence of Fisher-Yates swaps to a list of 'Card's.
-}
applySwaps :: Word8 -> [Card] -> [Word8] -> Array Word8 Card
applySwaps n xs rands = runSTArray $ do
    arr <- newListArray (0, n - 1) xs
    forM_ (zip [0 ..] rands) $ \(i, j) -> do
        vi <- readArray arr i
        vj <- readArray arr j
        writeArray arr j vi
        writeArray arr i vj
    pure arr

{- |
A single, unique playing 'Card' from a 'Deck' of 'Card's.

/Note: 'Card' values can only be produced from 'fullDeck'!/
-}
data Card = Card Rank Suit
  deriving (Eq, Ord) -- No 'Enum' instance so that 'Card'

{- |
The 'Rank' of a 'Card'.
-}
rank :: Card -> Rank
rank (Card r _) = r

{- |
The 'Suit' of a 'Card'.
-}
suit :: Card -> Suit
suit (Card _ s) = s

data Suit = Spades | Diamonds | Clubs | Hearts
  deriving (Bounded, Enum, Eq, Ord)

data Rank = Card2 | Card3 | Card4 | Card5 | Card6 | Card7 | Card8 | Card9 | Card10 | Jack | Queen | King | Ace
  deriving (Bounded, Enum, Eq, Ord)

instance Show Card where
  show (Card r s) = show r <> show s

instance Show Suit where
  show = \case
    Spades   -> "♠"
    Diamonds -> "♦"
    Clubs    -> "♣"
    Hearts   -> "♥"

instance Show Rank where
  show = \case
    Card2  -> "2"
    Card3  -> "3"
    Card4  -> "4"
    Card5  -> "5"
    Card6  -> "6"
    Card7  -> "7"
    Card8  -> "8"
    Card9  -> "9"
    Card10 -> "10"
    Jack   -> "J"
    Queen  -> "Q"
    King   -> "K"
    Ace    -> "A"
