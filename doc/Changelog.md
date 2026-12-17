# Changelog

All notable changes to this project are recorded in this file.

The format follows [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and the project uses the [Haskell Package Versioning Policy](https://pvp.haskell.org/)
for its version numbers.

## [Unreleased] — 0.1.0.0

### Added

- The Blackjack practicum: a terminal game of Blackjack written to teach
  functional programming architecture.
  - `Deck`: abstract `Card`, `Rank`, `Suit` and `Deck` types, and a
    Fisher–Yates shuffle that draws from `MonadRandom` and swaps in place
    with `ST`.
  - `DealerT`: a hand-built monad transformer over `StateT` that carries the
    PRNG, the deck and the discard pile, with `MonadTrans`, `MonadIO` and
    `MonadRandom` instances.
  - `Tabletop`: `Money`, hands of cards, the per-round `Tabletop`, and the
    opening deal.
  - `PlayerAction`: the player's decisions as plain data, with several
    interpretations (availability, menu keys, parsing).
  - `Player`: the `Player` interface as a record of functions, and the rules
    for which actions are legal.
  - `GamePlayT`: `ReaderT (Player m)` over `StateT Tabletop` over
    `DealerT m`, in which one round is played.
  - `Agents`: a monad-polymorphic sample turn, plus scripted (`State`, `ST`)
    and strategy-driven players.
  - `Blackjack`: the executable, with a player at the terminal.
- Documentation: `doc/README.md` (linked from the project root), describing
  the functional programming concepts the practicum demonstrates and
  reinforces.
- The Creative Commons Attribution 4.0 license, in `doc/LICENSE`, referenced
  from `blackjack.cabal`.
- A draft of `blackjackGame` in `Blackjack.hs`, resolving `Hit` and
  `Surrender`. `Split`, `DoubleDown` and `Stand` are still to do.
- Dealing shoes in `Deck`:
  - `ShoeSize`, an abstract number of decks in the inclusive range [1, 8],
    made with the smart constructor `shoeSize`. Its `Num` instance does
    arithmetic modulo 8, and every instance (`Eq`, `Ord`, `Show`, `Bounded`,
    `Enum`, `Num`, `Real`, `Integral`) stays within the range.
  - `dealingShoe`, which builds a shoe of that many full decks.
- `playAnotherGame :: Tabletop -> m Bool` in the `Player` interface:
  - scripted players always answer `True`;
  - `agentPlayer` takes a strategy for it;
  - the player at the terminal is asked "Play another game? [y/N]".
- `GameSeed` in `DealerT`: an abstract newtype over `StdGen`, made with the
  smart constructor `seedFrom :: Enum e => e -> GameSeed`. Its `RandomGen`
  and `SplitGen` instances are derived from `StdGen`'s.
- `gameplayLoop` in `Blackjack.hs`, which plays a whole game in any monad:
  - the dealer starts from a given `GameSeed` and deals from a given `Deck`
    without shuffling it first;
  - the player sits down with a given bank, of at least 1, and is dealt
    into the first round at once;
  - every round is played with `blackjackGame` until the player's
    `playAnotherGame` answers `False`, or the bank is empty, in which case
    the player is not asked;
  - it returns the final `DealerState` and `Tabletop`.
- This changelog, `doc/Changelog.md`, listed with `doc/README.md` under
  `extra-doc-files` in `blackjack.cabal`.
- `CLAUDE.md`, with the standing instruction to keep this changelog up to
  date.

### Changed

- `main` plays the whole game with `gameplayLoop`, starting with a bank of
  100:
  - `freshDealer` shuffles a full deck first, since `gameplayLoop` deals the
    deck as it is given;
  - every round is `blackjackGame` instead of `playerTurn`, and is settled
    by `blackjackGame` instead of being treated as a push;
  - the game ends when the player says no to "Play another game?" or the
    bank is empty, and then reports the money the player leaves with;
  - it no longer lists the actions played in each round.
- The dealer's generator is a `GameSeed`: `DealerState`, `withPRNG` and
  `freshDealer` use it in place of `StdGen`. `main` takes the only
  randomness it needs from `IO`, one `Int` from `randomIO`, and turns it into
  a `GameSeed` with `seedFrom`.
- `shuffleDeck` indexes cards with `Word16` instead of `Word8`, so that
  shoes of more than four decks can be shuffled.

### Fixed

- The menu keys and descriptions of `Surrender` (`R`) and `Split` (`P`) in
  `PlayerAction` were swapped.
- A truncated comment on `Card`'s `deriving` clause in `Deck`.
- A `Hit` in `blackjackGame` now clears `isFirstPlay`, so `DoubleDown`,
  `Surrender` and `Split` are no longer offered after a hit.
- `doc/README.md` described a `playRound` loop in `main` that no longer
  exists; it now describes `gameplayLoop`.

### Removed

- The unused `prompt` function from `Blackjack.hs`.

### Known issues

- `continuation`, `cardsDrawn` and `actionName` in `PlayerAction` are still
  `undefined`, so the game stops with an error at the action menu.
- In `blackjackGame`, `Stand`, `DoubleDown` and `Split` are still
  `undefined`. After a `Hit` only `Hit` and `Stand` are legal, and a hand
  over 21 is not detected, so a round with a hit can only end at the
  unfinished `Stand`.
- Rounds are not scored yet: a wager still on the table when a round ends is
  lost, and only a surrender returns half of it.
