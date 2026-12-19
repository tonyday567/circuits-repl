module Main (main) where

import Axioma.Bash (bashTopic)
import Axioma.Bus (busTopic)
import Axioma.Process (processTopic)
import Axioma.Repl (replTopic)
import Axioma.Transform (transformTopic)
import Circuit.Axioma.Test (Topics, runAxioma)

topics :: Topics
topics =
  [ ("repl", "repl oracles: the loop, speech acts, race and await", replTopic),
    ("bus", "bus oracles: stamper, addressing, threads, rest", busTopic),
    ("transform", "transform oracles: batching, queues, idle, wiring", transformTopic),
    ("process", "process oracles: a persistent real cabal REPL on a scratch bus", processTopic),
    ("bash", "bash oracles: a persistent real bash channel, state, serialisation, exit, timeout", bashTopic)
  ]

main :: IO ()
main = runAxioma "circuits-repl" topics
