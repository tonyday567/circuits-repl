module Main (main) where

import Axioma.Bus (busTopic)
import Axioma.Common (Verbosity (..))
import Axioma.Process (processTopic)
import Axioma.Repl (replTopic)
import Axioma.Transform (transformTopic)
import Circuit.Axioma.Test (runGroup, summary)
import Options.Applicative
import Prelude

topics :: [(String, String, Verbosity -> IO [Bool])]
topics =
  [ ("repl", "repl oracles: the loop, speech acts, race and await", replTopic),
    ("bus", "bus oracles: stamper, addressing, threads, rest", busTopic),
    ("transform", "transform oracles: batching, queues, idle, wiring", transformTopic),
    ("process", "process oracles: a persistent real cabal REPL on a scratch bus", processTopic)
  ]

topicParser :: Parser String
topicParser =
  subparser $
    commandGroup "Topics:"
      <> foldMap
        (\(name, description, _) -> command name (info (pure name <**> helper) (progDesc description)))
        topics
      <> command "all" (info (pure "all" <**> helper) (progDesc "run all topics"))

verbosityParser :: Parser Verbosity
verbosityParser =
  option
    (eitherReader readVerbosity)
    ( long "verbosity"
        <> short 'v'
        <> metavar "LEVEL"
        <> value Axioms
        <> showDefault
        <> help "package | topic | axioms"
    )
  where
    readVerbosity "package" = Right Package
    readVerbosity "topic" = Right Topic
    readVerbosity "axioms" = Right Axioms
    readVerbosity other = Left ("unknown verbosity: " ++ other)

data Options = Options String Verbosity

optionsParser :: Parser Options
optionsParser = Options <$> topicParser <*> verbosityParser

opts :: ParserInfo Options
opts =
  info
    (optionsParser <**> helper)
    ( fullDesc
        <> progDesc "Run circuits-repl oracles by topic"
        <> header "circuits-repl-axioma — topic-selectable axiom oracles"
    )

runTopic :: String -> Verbosity -> IO [Bool]
runTopic name =
  case [run | (name', _, run) <- topics, name == name'] of
    run : _ -> run
    [] -> error ("unknown topic: " <> name)

greenCircle :: String
greenCircle = "🟢"

redCircle :: String
redCircle = "🔴"

printCircle :: Bool -> IO ()
printCircle ok = putStr (if ok then greenCircle else redCircle)

runAxioms :: String -> IO ()
runAxioms topic = do
  results <- case topic of
    "all" -> concat <$> mapM (\(name, _, run) -> putStrLn ("=== " <> name <> " ===") *> run Axioms) topics
    name -> runTopic name Axioms
  if and results
    then putStrLn "\nAll tests passed."
    else error "Some tests failed."

runTopicLevel :: String -> IO ()
runTopicLevel topic = do
  ok <- case topic of
    "all" -> all summary <$> mapM (\(name, _, run) -> runGroup name (run Topic)) topics
    name -> summary <$> runGroup name (runTopic name Topic)
  putStrLn (if ok then "All tests passed." else "Some tests failed.")

runPackage :: String -> IO ()
runPackage topic = do
  results <- case topic of
    "all" -> concat <$> mapM (\(_, _, run) -> run Package) topics
    name -> runTopic name Package
  printCircle (and results)
  putStrLn ""

main :: IO ()
main = do
  Options topic verbosity <- execParser opts
  case verbosity of
    Axioms -> runAxioms topic
    Topic -> runTopicLevel topic
    Package -> runPackage topic
