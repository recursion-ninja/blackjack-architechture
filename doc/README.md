# Blackjack

*A functional programming architecture practicum.*

This repository holds a terminal game of Blackjack written in Haskell. It is
a *practicum*: a worked example to read, run, and extend, where each module
puts one or two ideas of functional program design into practice. The game
itself is kept modest. What it teaches is how the program is put together.

The whole program is about 1,100 lines across eight modules, short enough to
read in a sitting. It is still organised the way a larger functional
application would be:

* data types that rule out states the game should never reach;
* modules that protect their own invariants;
* a stack of monad transformers that gives each part of the game exactly the
  effects it needs;
* a pure core, with all input and output kept at the edge.


## Building and running

The project builds with `cabal`. It needs GHC 8.10 or later, for the
`ImportQualifiedPost` extension:

```bash
cabal run play-blackjack
```

Three definitions in `PlayerAction.hs` are left as `undefined` for you to
write: `continuation`, `cardsDrawn` and `actionName`. The program compiles
without them, but the first time the game needs one it stops with an
exception. That happens as soon as it shows you the menu of actions, so write
them before you play.


## Project layout

| Module            | Role                                                                                      |
| ----------------- | ----------------------------------------------------------------------------------------- |
| `Deck.hs`         | Cards, ranks, suits and decks, and how to shuffle a deck.                                 |
| `DealerT.hs`      | The `DealerT` monad transformer, which holds the PRNG, the deck and the discard pile.     |
| `Tabletop.hs`     | Money, hands of cards, the `Tabletop` for one round, and the opening deal.                |
| `PlayerAction.hs` | The decisions a player can make, and the ways to interpret them.                          |
| `Player.hs`       | The `Player` interface, written as a record of functions, and which actions are legal.    |
| `GamePlayT.hs`    | The `GamePlayT` monad transformer, in which one round is played.                          |
| `Agents.hs`       | A sample round, and players that are not people.                                          |
| `Blackjack.hs`    | The executable: a player at the terminal, a round of Blackjack, and the whole-game loop.  |

Each module imports only modules listed above it in the table.

A round of the game runs in this stack of monad transformers:

```text
GamePlayT m                         one round of Blackjack
 └─ ReaderT (Player m)              who is playing          (read only)
     └─ StateT Tabletop             what is on the table    (lasts one round)
         └─ DealerT m               the dealer
             └─ StateT DealerState  PRNG, deck, discards    (kept between rounds)
                 └─ m               IO, State s, ST s, Identity, ...
```


## Concepts

Each concept below is listed with where the project *demonstrates* it and how
the project *reinforces* it, by using it again elsewhere or by asking you to
use it yourself.

1. **Well-typed data representations.**
    Choose types whose values are exactly the meaningful states of the
    program, so that illegal states are hard or impossible to write down.

    *Demonstrated:*
    - `Suit` and `Rank` are plain enumerations that derive `Bounded` and
      `Enum`. So `fullDeck` is a list comprehension over
      `[minBound .. maxBound]` instead of 52 cards written out by hand, and
      `allPlayerActions` is built the same way.
    - `Deck` wraps a `Seq` because a deck is ordered and can be dealt from
      either end. `DiscardPile` wraps a `Set` because a discard pile has no
      order and holds each card at most once.
    - `PlayedCard` separates `FaceUp` from `FaceDown` cards, so a hand records
      what the player may see. A hidden card is shown as `??`.
    - `Tabletop` keeps the player's hands in a `NonEmpty`, so there is always
      a hand to play. `NonEmpty.head` finds it, with no `Maybe` and no error
      case.
    - `Money` is a `newtype` over `Word`. It cannot be mixed up with other
      numbers and it cannot be negative. `parseBet` shows how to read one
      without letting `-5` wrap around to an enormous bet.
    - Operations that can fail say so in their types:
      `dealFromTop :: Deck -> Maybe (Card, Deck)`, and
      `parsePlayerAction :: String -> Maybe PlayerAction`.

    *Reinforced:* `PlayerAction`, `Availability` and `Continuation` are small
    sum types that name the rules of the game, where a less careful program
    would use strings, flags or numbers. Each rule is then an exhaustive
    `case`, which `-Wall` checks. Adding a rule starts with changing a type,
    and the compiler then lists the code that has to follow.

2. **Module encapsulation and abstract data types.**
    A module's export list is its interface. Hiding constructors lets a module
    guarantee invariants that no other code can break.

    *Demonstrated:*
    - `Deck.hs` exports `Deck`, `Card`, `Rank` and `Suit` without their
      constructors. Nothing outside the module can make a `Card`, so every
      card in the program started out in `fullDeck`. Ranks and suits are read
      only through the queries `rank` and `suit`. The module is also compiled
      as `Safe` Haskell.
    - `DealerT.hs` exports the `FaceUp` constructor of `PlayedCard` but not
      `FaceDown`. Only the dealer can lay a card face down (`dealsFaceDown`),
      and only the dealer can turn it over (`revealsCard`).
    - `HandOfCards` is abstract: you build a hand with `emptyHand` and
      `addToHand`.
    - `DealerT` and `GamePlayT` are newtypes that hide their transformer
      stacks. `GamePlayT` also hides its `ReaderT` layer, so a round can ask
      the player a question but can never swap in a different player.
    - Helpers such as `applySwaps`, `withPRNG`, `dealOutCard` and
      `removeFromPlay` are not exported at all.

    *Reinforced:* every module has an explicit export list, and most group
    their exports into documented sections (data types, construction, queries,
    actions). `Deck.hs` and `DealerT.hs` explain in comments why constructors
    are hidden. Reading the export lists alone gives you the architecture. Try importing `Deck` and making a
    `Card` of your own: the compiler will refuse.

3. **Constrained polymorphism and the principle of least power.**
    Ask for the weakest type class constraint that does the job. A function
    that needs less can be used in more places, and its type tells you what it
    cannot do.

    *Demonstrated:*
    - `shuffleDeck :: MonadRandom m => Deck -> m Deck` can draw random numbers
      and do nothing else.
    - `agentPlayer` needs only `Applicative m`, because all it ever does is
      `pure`.
    - `fromCards :: Foldable t => t Card -> Deck` accepts a list, a set, a
      sequence or any other container of cards.
    - `GeneralizedNewtypeDeriving` derives `Num` and `Integral` for `Money`,
      and `Monad` and `MonadState` for the transformer newtypes, so wrapping a
      type costs no boilerplate. `InstanceSigs` makes the hand-written
      instances (`MonadTrans`, `MonadIO`, `MonadRandom`) document their own
      types.

    *Reinforced:* every action in `DealerT.hs`, `Tabletop.hs` and
    `GamePlayT.hs` works for any underlying monad `m`, and asks for nothing
    more than `Monad m`. The one module that commits to `IO` is
    `Blackjack.hs`.

4. **Purely functional randomness.**
    A pseudorandom number generator is an ordinary value. Drawing a number
    gives back a new generator along with it, so randomness has no side
    effects, and every shuffle can be reproduced from its seed.

    *Demonstrated:*
    - `DealerState` carries a `GameSeed` (`dealerPRNG`) next to the deck and
      the discard pile. `GameSeed` is an abstract newtype over the library's
      `StdGen`, made only by the smart constructor `seedFrom`, which turns
      any `Enum` value into a generator. Its `RandomGen` and `SplitGen`
      instances are derived from `StdGen`'s, so a `GameSeed` is itself a
      generator.
    - The `MonadRandom` instance for `DealerT` draws from that generator
      through `withPRNG`. `withPRNG` runs a `GameSeed -> (a, GameSeed)` function
      and stores the generator it returns. For an infinite stream of values
      (`getRandoms`, `getRandomRs`) the generator is split with `splitGen`:
      one half produces the stream, and the dealer keeps the other.
    - The randomness comes from the game's own generator, not from `m`. So a
      `Dealer` (a `DealerT` over `Identity`) shuffles exactly as well as a
      `DealerT IO`.
    - `shuffleDeck` is a Fisher–Yates shuffle. It first draws all the swap
      positions, then applies them in a separate, pure step, `applySwaps`.
    - The randomness touches `IO` exactly once: `main` draws one `Int` with
      `randomIO`, turns it into a `GameSeed` with `seedFrom`, and passes it to
      `freshDealer`.

    *Reinforced:* the generator lives in the same `StateT` as the deck, so
    randomness is just more state, handled the same way as in concept 6.
    Running `freshDealer` twice with the same seed (`seedFrom 42`, say) deals
    the same cards twice, which makes shuffled games testable.

5. **Local mutation with `ST`.**
    Some algorithms are naturally written with mutation. The `ST` monad lets a
    function mutate memory inside itself while staying pure from the outside.
    The type parameter `s` stops the mutable references from escaping.

    *Demonstrated:*
    - `applySwaps` performs the Fisher–Yates swaps in place on a mutable array
      and freezes the result with `runSTArray`. Its type,
      `Word8 -> [Card] -> [Word8] -> Array Word8 Card`, is still pure.
    - `scriptedPlayerST` keeps its place in a script of moves in an `STRef`,
      so it is a `Player (ST s)`.

    *Reinforced:* `Agents.hs` writes the scripted player twice, once in
    `State [PlayerAction]` and once with an `STRef` in `ST s`. The terminal
    prompt in `Blackjack.hs` uses an `IORef`. Comparing the three shows the
    trade-offs between pure state, local mutation and unrestricted mutation.

6. **The State monad.**
    A stateful computation is a function `s -> (a, s)`. `State` and `StateT`
    hide the passing of that state behind `get`, `put` and `modify`.

    *Demonstrated:*
    - `DealerT m a` is a newtype over `StateT DealerState m a`. `dealOutCard`,
      `discards` and `reshuffles` use `get`, `put` and `modify'` to take cards
      off the deck, add them to the discard pile, and shuffle the discard pile
      back into a new deck.
    - `GamePlayT` has a second, separate state, the `Tabletop` for the current
      round. `playerTurn` uses `modify` to clear `isFirstPlay` and to put dealt
      cards into the player's hand.
    - `scriptedPlayer` uses `State [PlayerAction]` to remember how far it has
      got through its script, taking each move with `state`.

    *Reinforced:* the two states last for different lengths of time. The
    `DealerState` carries on from one round to the next: `playBlackjack`
    returns it, and `gameplayLoop` passes it into the next round. The
    `Tabletop` lasts for one round. Each state sits behind its own newtype, so
    inside a round `get` always means the table, and the dealer's state is
    reached only through `dealer`. Meanwhile `gameplayLoop` passes the dealer
    and the bank from round to round by hand, as the arguments of its local
    `playRounds`, which is the same pattern written out explicitly.

7. **The Reader monad.**
    Reader provides a read-only environment that every part of a computation
    can see, without passing it as an argument.

    *Demonstrated:* the top layer of `GamePlayT` is `ReaderT (Player m)`, the
    player that the round is played against. `askPlayerAction` fetches the
    player with `ask`, shows it the table, and asks for a decision.
    `playBlackjack` supplies the player once, with `runReaderT game player`.

    *Reinforced:* the environment cannot be changed. Because the `ReaderT`
    layer is hidden inside the `GamePlayT` newtype, a round cannot even use
    `local` to replace the player for part of the game. It reaches the player
    only through `askPlayerAction`, which also enforces `legalActions`. The
    `Tabletop`, by contrast, does change during a round, so it lives in
    `StateT`. Choosing between Reader and State is a statement about what is
    allowed to change.

8. **Monad transformers.**
    Transformers build a monad with exactly the effects you need by stacking
    layers. Each layer adds one capability, and `lift` brings an action up
    from the layer below.

    *Demonstrated:*
    - `DealerT` is a transformer built by hand: a newtype over `StateT`, with
      hand-written `MonadTrans` (`lift = DealerT . lift`), `MonadIO` and
      `MonadRandom` instances. `Dealer` is the same transformer over
      `Identity`, with no other effects.
    - `GamePlayT m` stacks three layers on the base monad:
      `ReaderT (Player m) (StateT Tabletop (DealerT m))`. Its `lift` passes
      through all three (`GamePlayT . lift . lift . lift`), while `dealer`
      lifts a `DealerT` action through two (`GamePlayT . lift . lift`).
    - `playBlackjack` takes the stack apart in order: `runReaderT`, then
      `runStateT`, then `playedByDealerUsing`. It returns the result together
      with the final dealer state and table.
    - The `MonadIO` instances let `liftIO` pass through every layer at once.

    *Reinforced:* the stack diagram above shows the same base monad `m` in two
    places, at the bottom of the stack and inside `Player m`. That is what lets
    `askPlayerAction` `lift` the player's answer from `m` into the round. Each
    action is written in the lowest layer that can express it, and lifted to
    where it is needed. For example, `openingDeal` and `clearTable` are
    `DealerT` actions, and `playerTurn` is a `GamePlayT` action.

9. **Records of functions as interfaces.**
    A record whose fields are functions in some monad `m` is an interface. The
    code that uses it is written once, and each value of the record is an
    implementation with its own effects.

    *Demonstrated:* `Player m` has two fields,
    `placeBet :: Money -> m Money` and
    `chooseAction :: Tabletop -> m PlayerAction`. There are four
    implementations:
    - `consolePlayer :: Player IO` is a person at the terminal.
    - `scriptedPlayer` plays a fixed list of moves, purely, in
      `State [PlayerAction]`.
    - `scriptedPlayerST` plays the same kind of script in `ST s`.
    - `agentPlayer` turns a pure strategy, such as `hitOnceThenStand`, into a
      player in any monad.

    *Reinforced:* `playerTurn :: Monad m => GamePlayT m [PlayerAction]` is
    written once and works unchanged with all four players. So does
    `gameplayLoop`, which plays a whole game: `main` runs it with
    `consolePlayer`, and a test can run it with any player in `Agents.hs`.
    The game also protects itself from players that
    misbehave: `playBlackjack` and `askPlayerAction` keep asking until the bet
    is between 1 and the player's bank, and the action is legal. That is why the documentation for
    `agentPlayer` warns that its strategy must choose from `legalActions`: a
    pure function asked the same question gives the same answer, and would be
    asked forever.

10. **Abstract interpretation.**
    Keep a description separate from its meaning, and give it several
    interpretations. Each interpretation computes only the part of the meaning
    that one consumer needs, as a simpler, abstract version of the whole.

    *Demonstrated:*
    - `PlayerAction` is pure syntax: five constructors that say *what* the
      player decided and carry no cards, wager or game state. Each function on
      it interprets it into a different domain. `availability` gives an
      `Availability` (when the action is legal), `continuation` gives a
      `Continuation` (what becomes of the hand), `cardsDrawn` gives a number
      of cards, and `actionKey`, `actionName` and `describeAction` give text
      for a menu. `parsePlayerAction` goes the other way, from text back to a
      `PlayerAction`.
    - `Availability` is an abstract domain. Its three values summarise when an
      action is legal without mentioning any cards. `legalActions`, in
      `Player.hs`, checks that summary against a real `Tabletop`.
    - Whole programs get the same treatment. `playerTurn` is one description
      of a turn, and each choice of `m` and `Player m` gives it a different
      meaning: an interactive session in `IO`, a pure replay in `State`, a
      replay with mutation in `ST s`, or a computed strategy in `Identity`.

    *Reinforced:* the documentation for `PlayerAction.hs` frames each of these
    functions as an interpretation with one result per constructor. It also
    points out that adding a sixth action, such as insurance, makes the
    compiler point at every interpretation that has to learn about it. Three
    of the interpretations (`continuation`, `cardsDrawn` and `actionName`) are
    left for you to write. The same documentation suggests capturing the idea
    once, as an `interpret` function that takes a record with one field per
    constructor. Writing it, and rewriting the existing functions with it, is
    a natural next step.

11. **Functional core, imperative shell.**
    Keep the logic pure, or polymorphic in its effects, and confine real input
    and output to a thin layer at the edge of the program. Check input there,
    once, and turn it into well-typed values.

    *Demonstrated:* `Blackjack.hs` is the only module that uses `IO`
    directly, in `consolePlayer`, the prompt helpers (`promptLine` and
    `promptWith`) and `main`. Everything else (dealing, shuffling, the
    rules, a round, and the whole game in `gameplayLoop`) works in any
    monad. Untrusted input becomes a typed value at the boundary:
    `promptWith` takes a parser of type `String -> Maybe a` and asks again
    until the parser succeeds. Parsers are
    narrowed by composition, as in `parseBetUpTo` and in
    ``mfilter (`elem` legal) . parsePlayerAction``.

    *Reinforced:* the game can be played with no `IO` at all, using the
    players in `Agents.hs` and running the result with `runIdentity`,
    `runState` or `runST`. That is what makes it testable. The `MonadIO`
    instances are the one deliberate way out, available only when `m` itself
    can perform `IO`.

12. **Recursion and monadic control flow.**
    In a functional program, a loop is recursion, and control structures are
    ordinary functions over monadic actions.

    *Demonstrated:*
    - `playerTurn` calls itself after each `Hit`, adding the decision to the
      front of the list it returns. `askPlayerAction` and `askBet` call
      themselves to ask again, and `dealOutCard` reshuffles and tries again
      when the deck runs out.
    - `gameplayLoop`, in `Blackjack.hs`, plays every round with a local
      `playRounds` that calls itself. The loop's state, the dealer and the
      bank, is passed explicitly from one round to the next, so it runs in
      any monad. `blackjackGame` calls itself after each `Hit`.
    - `reshuffles` empties the deck with `unfoldr dealFromTop`, which turns a
      single step into a whole list.
    - `whileM_`, in `Blackjack.hs`, is a loop combinator written in a few
      lines. Library combinators (`forM`, `forM_`, `unless`, `mfilter`) do the
      rest.

    *Reinforced:* every repetition in the project takes one of these forms.
    `promptWith` writes a retry loop in
    imperative style, with `whileM_` and an `IORef`. Compare it with `askBet`
    in `GamePlayT.hs`, which does the same job by calling itself.


## Extending the game

The game is not finished, and each gap is a chance to practise the concepts
above.

* Write `continuation`, `cardsDrawn` and `actionName` in `PlayerAction.hs`.
* `blackjackGame`, the round `main` plays, carries out `Hit` and
  `Surrender`, but `Stand`, `DoubleDown` and `Split` are still `undefined`.
  Finish them, guided by `continuation` and `cardsDrawn`.
* The dealer never plays its hand. Reveal the hole card with `revealsCard`
  and draw cards by the house rules.
* Nothing is scored yet: a wager still on the table when a round ends is
  lost, and only a surrender gives half of it back. Score the hands and
  settle the bets in `blackjackGame`.
* Write tests that play whole games with `gameplayLoop`, using
  `scriptedPlayer` or `agentPlayer`, a fixed seed and a deck in a chosen
  order, with no `IO` involved.


## License

This work is licensed under the
[Creative Commons Attribution 4.0 International License](https://creativecommons.org/licenses/by/4.0/)
(CC BY 4.0). You may share and adapt it for any purpose, as long as you give
appropriate credit. The full legal code is in `doc/LICENSE`.
