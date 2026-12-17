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
  , dealingShoe
    -- ** Deconstruction
  , dealFromTop
  , dealFromBottom
    -- ** Queries
  , rank
  , suit
    -- ** Permutation
  , shuffleDeck
    -- * Shoe
    -- ** Data-type
  , ShoeSize() -- Don't export the constructor, so a shoe always holds 1 to 8 decks
    -- ** Construction
  , shoeSize
  ) where

import Control.Monad (forM, forM_)
import Control.Monad.Random.Class
import Data.Array (Array)
import Data.Array.ST (newListArray, readArray, runSTArray, writeArray)
import Data.Foldable (fold, toList)
import Data.Sequence (Seq (..))
import Data.Sequence qualified as Seq
import Data.Word (Word8, Word16)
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
A Dealer's Shoe containing a number of 52 card 'Deck's equal to the supplied 'ShoeSize'.
-}
dealingShoe :: ShoeSize -> Deck
dealingShoe (ShoeSize n) = Deck . fold $ replicate (fromEnum n) cards
  where
    Deck cards = fullDeck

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
applySwaps :: Word16 -> [Card] -> [Word16] -> Array Word16 Card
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
  deriving (Eq, Ord) -- No 'Enum' instance so that 'Card's cannot be made with 'toEnum'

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

{- --- --- --- Data-type: Shoe Size --- --- --- -}

{-|
The number of decks combined together during play.

This number must be strictly within the inclusive range \([1, 8]\). The
constructor is not exported, so the only ways to make a 'ShoeSize' are the
smart constructor 'shoeSize', which refuses a number outside the range, and
the type-class instances below, each of which keeps its result inside it:

  * 'Bounded': 'minBound' is 1 and 'maxBound' is 8.

  * 'Enum': 'toEnum' accepts only 1 to 8, and 'succ' 'maxBound' and
    'pred' 'minBound' are errors, as for any bounded enumeration.
    Enumerations such as @[minBound ..]@ stop at 'maxBound'.

  * 'Num': arithmetic is modular, like a clock face numbered 1 to 8. Every
    result is reduced modulo 8 into the range \([1, 8]\), with 8 standing in
    for 0. So @7 + 2 == 1@, @3 * 4 == 4@, @negate 3 == 5@, @fromInteger 0 == 8@
    and @fromInteger 10 == 2@. This makes 'ShoeSize' the integers modulo 8,
    and the usual laws of 'Num' hold. 'abs' is the identity and 'signum' is
    always 1, since every 'ShoeSize' is positive.

  * 'Integral' (and its superclass 'Real'): 'toInteger' gives the number 1 to
    8. 'quot' and 'rem' are computed on those numbers and then reduced, as in
    'Num', so a remainder of 0 is 8. Division by zero cannot happen, because
    no 'ShoeSize' is 0. This keeps the law
    @(x \`quot\` y) * y + (x \`rem\` y) == x@.

Because 8 behaves as 0 in arithmetic, use 'shoeSize' rather than a numeric
literal to read a number that might be out of range: @fromInteger 9@ is
quietly 1, while @shoeSize 9@ is 'Nothing'.
-}
newtype ShoeSize = ShoeSize Word8
  deriving (Eq, Ord)

{- |
Smart constructor for a 'ShoeSize'.

Since the 'ShoeSize' constructor is not exported, this is how a number from
outside the module, such as one the player typed, becomes a 'ShoeSize'. It
gives 'Nothing' unless the number is within the inclusive range \([1, 8]\),
and never wraps an out-of-range number around the way the 'Num' instance does:

> shoeSize (6 :: Int)  == Just 6
> shoeSize (0 :: Int)  == Nothing
> shoeSize (9 :: Word) == Nothing
-}
shoeSize :: Integral i => i -> Maybe ShoeSize
shoeSize n
  | inShoeRange m = Just . ShoeSize $ fromInteger m
  | otherwise     = Nothing
  where
    m = toInteger n

{- |
Whether a number is within the inclusive range \([1, 8]\) of a 'ShoeSize'.
-}
inShoeRange :: Integer -> Bool
inShoeRange m = m >= 1 && m <= 8

{- |
Reduce any 'Integer' modulo 8 into the inclusive range \([1, 8]\), with 8
standing in for 0. Every 'Num' and 'Integral' result passes through here.
-}
wrapShoeSize :: Integer -> ShoeSize
wrapShoeSize m = ShoeSize . fromInteger $ (m - 1) `mod` 8 + 1

{- |
Lift a binary operation on 'Integer's to a modular operation on 'ShoeSize's.

Working in 'Integer' means an intermediate result such as @8 * 8@ cannot
overflow the 'Word8' representation before it is reduced.
-}
shoeArithmetic :: (Integer -> Integer -> Integer) -> ShoeSize -> ShoeSize -> ShoeSize
shoeArithmetic op x y = wrapShoeSize $ toInteger x `op` toInteger y

{- |
Shown as the plain number of decks, such as @6@, matching how numeric
literals of type 'ShoeSize' are written.
-}
instance Show ShoeSize where
  showsPrec d (ShoeSize n) = showsPrec d n

instance Bounded ShoeSize where
  minBound = ShoeSize 1
  maxBound = ShoeSize 8

instance Enum ShoeSize where
  fromEnum (ShoeSize n) = fromEnum n

  toEnum i
    | inShoeRange (toInteger i) = ShoeSize $ toEnum i
    | otherwise = error $
        "Deck.ShoeSize.toEnum: " <> show i <> " is outside the range [1, 8]"

  succ x
    | x == maxBound = error "Deck.ShoeSize.succ: bad argument, already maxBound"
    | otherwise     = toEnum $ fromEnum x + 1

  pred x
    | x == minBound = error "Deck.ShoeSize.pred: bad argument, already minBound"
    | otherwise     = toEnum $ fromEnum x - 1

  -- Stop at whichever bound the enumeration is heading towards, instead of
  -- running past it into 'toEnum' errors.
  enumFrom x = enumFromTo x maxBound

  enumFromThen x y = enumFromThenTo x y bound
    where
      bound
        | y >= x    = maxBound
        | otherwise = minBound

instance Num ShoeSize where
  (+) = shoeArithmetic (+)
  (-) = shoeArithmetic (-)
  (*) = shoeArithmetic (*)
  negate      = wrapShoeSize . negate . toInteger
  abs         = id
  signum      = const 1
  fromInteger = wrapShoeSize

instance Real ShoeSize where
  toRational = toRational . toInteger

instance Integral ShoeSize where
  toInteger (ShoeSize n) = toInteger n

  quotRem x y = (wrapShoeSize q, wrapShoeSize r)
    where
      (q, r) = toInteger x `quotRem` toInteger y
