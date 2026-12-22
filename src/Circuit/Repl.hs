-- | Repl-loop agents.
--
-- An agent is a repl loop: read, evaluate, print, loop. The loop is a
-- 'Moore' over pure functions. 'commit' is read-and-evaluate and 'emit'
-- prints the fresh channel. The initial channel is explicit at the Repl
-- boundary; 'turn' and 'runRepl' use ordinary commits from that channel.
--
-- Read and evaluate are one leg because they share a domain: "read"
-- names the arrival of the @(state, input)@ pair, not a computation —
-- there is no intermediate value to separate. Print is its own leg
-- because its input, the fresh channel, exists only after evaluate
-- completes, and because operationally a print can be late or never
-- happen.
--
-- The output of a turn is @Maybe o@: a payload, or nothing. Nothing
-- covers "evaluated, nothing to say"; it does not cover death — a
-- crashed repl returns no answer at all, and no pure type names that.
module Circuit.Repl
  ( -- * the repl
    Repl,
    fixedBirth,

    -- * runners
    turn,
    runRepl,
    session,

    -- * compositions
    await,
    race,
  )
where

import Circuit.Channel (Channel (..), Moore)
import Circuit.Tensor (Bias (..))

-- | A repl-loop agent over pure functions: an explicit initial state and a
-- recurrent machine with state @s@ on the channel wire, input @i@, and at
-- most one payload about @o@ per turn.
type Repl s i o = (s, Moore (,) s (->) i (Maybe o))

-- | A seat from a fixed newborn state. The birth supplies the initial channel
-- and every turn uses the same evaluate leg.
fixedBirth :: (() -> s) -> ((s, i) -> s) -> (s -> Maybe o) -> Repl s i o
fixedBirth b k e = (b (), Channel k (\s -> (s, e s)))

-- | One turn: evaluate the input into the fresh channel, print from the
-- fresh channel.
turn :: Repl s i o -> (s, i) -> (s, Maybe o)
turn (_, Channel k e) (s, i) = let s' = k (s, i) in (s', snd (e s'))

-- | A full session from the explicit initial channel. No input, no turn and
-- no initial observation; this Repl runner retains its established schedule.
runRepl :: Repl s i o -> [i] -> [(s, Maybe o)]
runRepl (seed, Channel k e) = go seed
  where
    go _ [] = []
    go s (i : is) = let s' = k (s, i) in (s', snd (e s')) : go s' is

-- | The outputs of a session, states dropped.
session :: Repl s i o -> [i] -> [Maybe o]
session r is = snd <$> runRepl r is

-- | The product: both legs receive the input, both states advance, and
-- the composite's payload is the pair of leg outputs. The composite
-- prints nothing exactly when both legs do.
await ::
  Repl s1 i o ->
  Repl s2 i o ->
  Repl (s1, s2) i (Maybe o, Maybe o)
await (seed1, Channel k1 e1) (seed2, Channel k2 e2) =
  ( (seed1, seed2),
    Channel
      (\((s1, s2), i) -> (k1 (s1, i), k2 (s2, i)))
      ( \(s1, s2) ->
          ( (s1, s2),
            case (snd (e1 s1), snd (e2 s2)) of
              (Nothing, Nothing) -> Nothing
              pair -> Just pair
          )
      )
  )

-- | Choice: both legs receive the input and both states advance — the
-- pure corner has nothing to cancel, so both turns land — and the
-- composite's output is one leg's. 'Nothing' loses to any payload; two
-- payloads are decided by the explicit 'Bias'; two 'Nothing's are
-- 'Nothing'.
--
-- What is revoked is the loser's print, not its turn. The stronger
-- semantics — the loser's state update rolled back, STM @orElse@-style
-- — needs the stale state to live somewhere, which doubles the
-- channel; deferred (loom/repl.md §idk).
race ::
  Bias ->
  Repl s1 i o ->
  Repl s2 i o ->
  Repl (s1, s2) i o
race bias (seed1, Channel k1 e1) (seed2, Channel k2 e2) =
  ( (seed1, seed2),
    Channel
      (\((s1, s2), i) -> (k1 (s1, i), k2 (s2, i)))
      ( \(s1, s2) ->
          ( (s1, s2),
            case (snd (e1 s1), snd (e2 s2)) of
              (Just x, Just y) -> case bias of
                LeftFirst -> Just x
                RightFirst -> Just y
              (Just x, Nothing) -> Just x
              (Nothing, Just y) -> Just y
              (Nothing, Nothing) -> Nothing
          )
      )
  )
