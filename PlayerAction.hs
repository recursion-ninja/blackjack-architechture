{-# LANGUAGE LambdaCase #-}

{- |
The choices a player may make when it is their turn.

A 'PlayerAction' is only the player's /decision/. It carries no cards, no
wager and no game state, so it says /what/ the player chose and nothing about
/how/ that choice is carried out. Giving a decision a meaning is the job of an
interpreter, and there may be many of them:

  * the real game, which deals cards and moves money;
  * a menu, which only needs a name and a key for each action;
  * a rule checker, which only needs to know when an action is legal;
  * a strategy table or a test, which only needs to count or compare them.

Each of these is an /interpretation/ of the same five constructors. 'interpret'
captures that idea once: an interpretation is a record with one result per
constructor, and every function in this module is built that way. Because the
record has one field per constructor, adding a sixth action (insurance, say)
makes the compiler point at every interpretation that must learn about it.
-}
module PlayerAction
  ( -- * Actions
    -- ** Data-type
    PlayerAction(..)
    -- ** Enumeration
  , allPlayerActions

    -- * Rules
    -- ** When an action may be taken
  , Availability(..)
  , availability
    -- ** What an action does
  , Continuation(..)
  , continuation
  , cardsDrawn

    -- * Interacting with the player
  , actionKey
  , actionName
  , describeAction

    -- * Parsing player input
  , parsePlayerAction
  ) where

import Data.Char (isSpace, toLower)
import Data.List (isPrefixOf)
import Prelude

{- |
A decision made by the player on one hand of Blackjack.
-}
data PlayerAction
  = Hit
    -- ^ Take one more card, and keep playing the hand.
  | Stand
    -- ^ Take no more cards; the hand is final.
  | DoubleDown
    -- ^ Double the wager, take exactly one more card, and then stand.
  | Surrender
    -- ^ Give up the hand immediately, forfeiting half the wager.
  | Split
    -- ^ Separate a pair into two hands, each played out in its own right.
  deriving (Bounded, Enum, Eq, Ord, Show)

{- |
Every 'PlayerAction', in the order they are declared.
-}
allPlayerActions :: [PlayerAction]
allPlayerActions = [ minBound .. maxBound ]

{- --- --- --- Rules --- --- --- -}

{- |
When a 'PlayerAction' may legally be chosen.

Blackjack lets a player 'Hit' or 'Stand' whenever it is their turn, but the
remaining three are opening moves: they may only be taken as the very first
decision on a hand, while it still holds exactly the two cards it was dealt.
'Split' is narrower still, as those two cards must also form a pair.

These are the conditions this module can speak about. A real table has house
rules besides, and an interpreter is free to refuse an action that is
'AnyTime' here.
-}
data Availability
  = AnyTime
    -- ^ Legal on any turn: 'Hit' and 'Stand'.
  | OpeningOnly
    -- ^ Legal only as the first decision on a two card hand.
  | OpeningPairOnly
    -- ^ Legal only as the first decision, and only on a matching pair.
  deriving (Bounded, Enum, Eq, Ord, Show)

{- |
When the given 'PlayerAction' may be chosen.
-}
availability :: PlayerAction -> Availability
availability = \case
  Hit        -> AnyTime
  Stand      -> AnyTime
  DoubleDown -> OpeningOnly
  Surrender  -> OpeningOnly
  Split      -> OpeningPairOnly

{- |
What becomes of a hand once the 'PlayerAction' has been carried out.

This is what an interpreter needs in order to know whether to ask the player
for another decision, to move on to the next hand, or to settle up.
-}
data Continuation
  = KeepPlaying
    -- ^ The hand stands open, so the player decides again.
  | HandIsFinal
    -- ^ No more decisions; the hand is played out as it stands.
  | HandIsSplit
    -- ^ The hand becomes two hands, each needing to be played in turn.
  | HandIsForfeit
    -- ^ The hand is given up, and is not compared against the dealer.
  deriving (Bounded, Enum, Eq, Ord, Show)

{- |
What becomes of the hand after the given 'PlayerAction'.

Note that 'DoubleDown' ends the hand even though it draws a card: the one card
it takes is the last the hand will ever receive.
-}
continuation :: PlayerAction -> Continuation
continuation = undefined

{- |
How many cards the dealer must deal to carry out the 'PlayerAction'.

'Split' draws two, one onto each of the hands it creates.
-}
cardsDrawn :: PlayerAction -> Word
cardsDrawn = undefined

{- --- --- --- Interacting with the player --- --- --- -}

{- |
The single character a player types to choose the 'PlayerAction'.

@P@ stands for /pair/ and @R@ for /surrender/, because @S@ was already taken
by 'Stand'; these are the letters a Blackjack table conventionally uses.
-}
actionKey :: PlayerAction -> Char
actionKey = \case
  Hit        -> 'H'
  Stand      -> 'S'
  DoubleDown -> 'D'
  Surrender  -> 'R'
  Split      -> 'P'

{- |
The name of the 'PlayerAction', as it would be spoken at a table.
-}
actionName :: PlayerAction -> String
actionName = undefined

{- |
A one line description of the 'PlayerAction', suitable for a menu, such as:

> [H] Hit: take another card
-}
describeAction :: PlayerAction -> String
describeAction action =
    [ '[', actionKey action, ']', ' ' ] <> actionName action <> ": " <> what action
  where
    what = \case
      Hit        -> "take another card"
      Stand      -> "take no more cards"
      DoubleDown -> "double the wager, take one last card"
      Surrender  -> "give up the hand, forfeiting half the wager"
      Split      -> "play the pair as two separate hands"

{- --- --- --- Parsing --- --- --- -}

{- |
Read a 'PlayerAction' from whatever the player typed.

The answer is forgiving about how it is written:

  * case does not matter, and spaces, hyphens and underscores are ignored, so
    @\"Double Down\"@, @\"double-down\"@ and @\" DOUBLEDOWN \"@ all agree;
  * the single key from 'actionKey' is accepted: @h@, @s@, @d@, @p@ or @r@;
  * so is the full name from 'actionName', or the extra name @pair@ for 'Split';
  * and so is the start of a name, as long as only one action begins that way:
    @dou@ is 'DoubleDown' and @sur@ is 'Surrender'. A lone letter is always
    read as a key, so @s@ is 'Stand' and never the start of 'Split'.

Anything else, including an empty line, is not a decision, so the answer is
'Nothing' and the caller should ask again. This fits 'promptWith' directly:

> action <- promptWith parsePlayerAction "What do you do?"
-}
parsePlayerAction :: String -> Maybe PlayerAction
parsePlayerAction input = case normalise input of
    []    -> Nothing
    [key] -> lookup key keys
    word  -> case filter (startsWith word) names of
      [(_, action)] -> Just action
      _             -> Nothing   -- no name, or more than one, starts this way
  where
    keys  = [ (toLower (actionKey a), a) | a <- allPlayerActions ]
    names = [ (normalise (actionName a), a) | a <- allPlayerActions ]
         <> [ ("pair", Split) ]

    startsWith word (name, _) = word `isPrefixOf` name

    -- Lower case, with no spaces, hyphens or underscores anywhere.
    normalise = fmap toLower . filter (\c -> not (isSpace c || c `elem` "-_"))
