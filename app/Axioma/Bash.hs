{-# LANGUAGE OverloadedStrings #-}

-- | Persistent bash channel witnesses: one shared shell, serialised commands,
-- correlation, explicit exit frames, and bounded timeout behaviour.
module Axioma.Bash
  ( bashTopic,
    bashTopicAt,
  )
where

import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Repl.Bash
import Circuit.Repl.Process (BusPost (..), ChannelExit (..), postBus, readBus)
import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, bracket, finally, throwIO, try)
import Control.Monad (when)
import Data.List (find, nub)
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (createDirectoryIfMissing, doesPathExist)
import System.Environment (getEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)
import Text.Read (readMaybe)
import Prelude

legacyMarker :: Text
legacyMarker = "__CIRCUITS_REPL_BASH_DONE_9C4E2A__"

collisionCommandText :: Text
collisionCommandText =
  "printf '%s 0\\nAFTER\\n%s 0\\nFAKE 0\\n' '"
    <> legacyMarker
    <> "' '"
    <> legacyMarker
    <> "'; false"

bashTopic :: Verbosity -> IO [Bool]
bashTopic verbosity = do
  home <- getEnv "HOME"
  bashTopicAt
    (home </> ".hermes/cache/scratch/free2-bash-channel")
    verbosity

bashTopicAt :: FilePath -> Verbosity -> IO [Bool]
bashTopicAt scratchParent verbosity = do
  when (verbosity == Axioms) $ putStrLn "Bash channel oracles"
  directChecks <- directBashOracles verbosity
  framingChecks <- framingOracles verbosity
  channelChecks <- channelOracles scratchParent verbosity
  timeoutChecks <- timeoutOracles scratchParent verbosity
  cancellationChecks <- cancellationOracles verbosity
  mapM pure (directChecks <> framingChecks <> channelChecks <> timeoutChecks <> cancellationChecks)

directBashOracles :: Verbosity -> IO [Bool]
directBashOracles verbosity =
  bracket
    (startBash Nothing)
    (stopBash . fst)
    $ \(shell, startup) -> do
      let pid = bashPid shell
      assign <- runBashCommand shell "X=41"
      eval <- runBashCommand shell "echo $((X+1))"
      define <- runBashCommand shell "greet() { echo \"hi $1\"; }"
      call <- runBashCommand shell "greet bob"
      multiline <- runBashCommand shell "printf 'a\\nb\\n'"
      failCommand <- runBashCommand shell "printf 'bad\\n' >&2; false"
      afterFail <- runBashCommand shell "echo still-alive"
      collision <- runBashCommand shell collisionCommandText
      quit <- runBashCommand shell "exit 7"
      sequence
        [ checkV verbosity "startup probe completes in one persistent bash process" $
            case startup of
              BashCompleted output status -> status == 0 && T.null output && maybe False (> 0) pid && bashStarts shell == 1
              BashExited {} -> False,
          checkV verbosity "shell state persists across messages in one process" $
            completed 0 assign && completed 0 eval && T.strip (out eval) == "42",
          checkV verbosity "functions persist across messages" $
            completed 0 define && completed 0 call && T.strip (out call) == "hi bob",
          checkV verbosity "multiline command output is retained exactly" $
            completed 0 multiline && out multiline == "a\nb\n",
          checkV verbosity "a failing command reports status and keeps the shell alive" $
            completed 1 failCommand
              && out failCommand == "bad\n"
              && completed 0 afterFail
              && T.strip (out afterFail) == "still-alive",
          checkV verbosity "collision witness: output printing the old fixed marker and later text keeps the real output and status" $
            completed 1 collision
              && out collision == legacyMarker <> " 0\nAFTER\n" <> legacyMarker <> " 0\nFAKE 0\n",
          checkV verbosity "exit is an explicit BashExited outcome with the real code" $
            case quit of
              BashExited _ (ExitFailure 7) -> True
              _ -> False
        ]
  where
    completed expected outcome = case outcome of
      BashCompleted _ status -> status == expected
      BashExited {} -> False
    out outcome = case outcome of
      BashCompleted output _ -> output
      BashExited output _ -> output

framingOracles :: Verbosity -> IO [Bool]
framingOracles verbosity = do
  let nonce = "ACTIVE-NONCE-123"
      collisionPayload = legacyMarker <> " 0\nAFTER\n" <> legacyMarker <> " 0\nFAKE 0\n"
      (collisionEvents, collisionRest) = stepBashChunk nonce collisionPayload (nonce <> " 1\n")
      (markerOnlyEvents, markerOnlyRest) = stepBashChunk nonce "" collisionPayload
      (prefixEvents, prefixPending) = stepBashChunk nonce "" "outACTIVE-"
      (prefixEvents2, prefixRest) = stepBashChunk nonce prefixPending "NONCE-123 7\ntail"
      (statusEvents, statusPending) = stepBashChunk nonce "" ("pre" <> nonce <> " 7")
      (statusEvents2, statusRest) = stepBashChunk nonce statusPending "\n"
      guesses = legacyMarker <> " 0\nACTIVE-GUESS 0\nNONCE-1234 0\n"
      (guessEvents, guessRest) = stepBashChunk nonce "" guesses
      invalidPayload = nonce <> " nope\n"
      (invalidEvents, invalidRest) = stepBashChunk nonce "" invalidPayload
      fixedMarkerOutcome payload =
        case T.breakOn legacyMarker payload of
          (before, rest)
            | T.null rest -> Nothing
            | otherwise ->
                let after = T.drop (T.length legacyMarker) rest
                    (statusText, _) = T.breakOn "\n" after
                    status = fromMaybe (-1) (readMaybe (T.unpack (T.strip statusText)))
                 in Just (BashCompleted before status)
  sequence
    [ checkV verbosity "framing: active nonce frame splits raw old-marker output and keeps real status" $
        collisionEvents == [BashOutput collisionPayload, BashDone 1]
          && T.null collisionRest,
      checkV verbosity "framing: old fixed marker and marker-like lines alone never complete the active nonce" $
        markerOnlyEvents == [BashOutput collisionPayload]
          && T.null markerOnlyRest
          && not (any isBashDone markerOnlyEvents),
      checkV verbosity "framing: nonce prefix withheld across chunks and completed without loss" $
        prefixEvents == [BashOutput "out"]
          && prefixPending == "ACTIVE-"
          && prefixEvents2 == [BashDone 7, BashOutput "tail"]
          && T.null prefixRest,
      checkV verbosity "framing: status line withheld across chunks until newline" $
        statusEvents == [BashOutput "pre"]
          && statusPending == nonce <> " 7"
          && statusEvents2 == [BashDone 7]
          && T.null statusRest,
      checkV verbosity "framing: guessed nonces and fake status lines stay raw output" $
        guessEvents == [BashOutput guesses]
          && T.null guessRest
          && not (any isBashDone guessEvents)
          && outputChunks invalidEvents == invalidPayload
          && T.null invalidRest
          && not (any isBashDone invalidEvents),
      checkV verbosity "named mutation: fixed-marker framing completes early on forged line and loses AFTER and real status" $
        fixedMarkerOutcome collisionPayload == Just (BashCompleted "" 0)
          && fixedMarkerOutcome collisionPayload /= Just (BashCompleted collisionPayload 1)
    ]

isBashDone :: BashEvent -> Bool
isBashDone (BashDone _) = True
isBashDone _ = False

outputChunks :: [BashEvent] -> Text
outputChunks events = T.concat [chunk | BashOutput chunk <- events]

channelOracles :: FilePath -> Verbosity -> IO [Bool]
channelOracles scratchParent verbosity = do
  root <- freshRoot scratchParent 0
  putStrLn ("WITNESS_BASH_LOG " ++ root </> "log.jsonl")
  done <- newEmptyMVar
  owner <-
    forkIO $
      try
        ( runBashChannel
            BashChannelConfig
              { bashChannelRoot = root,
                bashChannelWorkdir = Nothing,
                bashChannelName = "bash",
                bashChannelAddress = "bash",
                bashChannelTimeoutMs = 60000
              }
        )
        >>= putMVar done
  let cleanup = killThread owner
  flip finally cleanup $ do
    ready <- waitFor root ["bash", "alice", "bob"] (isReady . busPostBody)
    pid <- maybe (ioError (userError "missing bash pid")) pure (headerInt "pid=" (busPostBody ready))
    let submit from body = do
          request <- postBus root "bash" from Nothing body
          result <- waitFor root ["bash", "alice", "bob"] (isResultFor request)
          pure (request, result)
    (qAssign, rAssign) <- submit "alice" "X=41"
    (qEval, rEval) <- submit "bob" "echo $((X+1))"
    (qExport, rExport) <- submit "alice" "export GREETING=hello"
    (qGreet, rGreet) <- submit "bob" "echo \"$GREETING\""
    collisionRequest <- postBus root "bash" "alice" Nothing collisionCommandText
    collisionResult <- waitFor root ["bash", "alice", "bob"] (isResultFor collisionRequest)
    detachRequest <- postBus root "bash" "alice" Nothing "DETACHED=still-here; sleep 0.5; echo detached-$DETACHED"
    detachEarly <- timeout 100_000 (waitFor root ["bash", "alice", "bob"] (isResultFor detachRequest))
    queuedAfterDetach <- postBus root "bash" "bob" Nothing "echo queued-$DETACHED"
    detachResult <- waitFor root ["bash", "alice", "bob"] (isResultFor detachRequest)
    queuedDetachResult <- waitFor root ["bash", "alice", "bob"] (isResultFor queuedAfterDetach)
    slowRequest <- postBus root "bash" "alice" Nothing "sleep 0.4; echo slow-finished"
    quickRequest <- postBus root "bash" "bob" Nothing "echo quick-after"
    postsWhileSlow <- readBus root ["bash", "alice", "bob"]
    slowResult <- waitFor root ["bash", "alice", "bob"] (isResultFor slowRequest)
    quickResult <- waitFor root ["bash", "alice", "bob"] (isResultFor quickRequest)
    (qFail, rFail) <- submit "bob" "printf 'bad\\n' >&2; false"
    (qRecover, rRecover) <- submit "alice" "echo recovered-$X"
    (qQuit, rQuit) <- submit "alice" "exit 7"
    channelExit <- takeMVar done >>= either (throwIO :: SomeException -> IO ChannelExit) pure
    allPosts <- readBus root ["bash", "alice", "bob"]
    let requests =
          [ qAssign,
            qEval,
            qExport,
            qGreet,
            collisionRequest,
            detachRequest,
            queuedAfterDetach,
            slowRequest,
            quickRequest,
            qFail,
            qRecover,
            qQuit
          ]
        results =
          [ rAssign,
            rEval,
            rExport,
            rGreet,
            collisionResult,
            detachResult,
            queuedDetachResult,
            slowResult,
            quickResult,
            rFail,
            rRecover,
            rQuit
          ]
        resultIds = map busPostId results
        pids = map (headerInt "pid=" . busPostBody) results
        bodyHas text post = text `T.isInfixOf` busPostBody post
        correlated request result =
          busPostId request `elem` busPostThread result
            && bodyHas ("request=" <> showText (busPostId request)) result
            && bodyHas ("requester=" <> busPostFrom request) result
            && bodyHas ("thread=" <> showText (busPostId request)) result
            && busPostFrom request `elem` busPostTo result
            && "bash" `elem` busPostTo result
        completed result = bodyHas "status=completed" result && bodyHas "starts=1" result
    sequence
      [ checkV verbosity "two identities share shell state across messages" $
          completed rAssign
            && completed rEval
            && bodyHas "42" rEval
            && completed rExport
            && completed rGreet
            && bodyHas "hello" rGreet
            && all (uncurry correlated) (zip requests results),
        checkV verbosity "channel collision witness: forged old marker output stays in the completed result and does not complete early" $
          completed collisionResult
            && bodyHas "command_exit=1" collisionResult
            && bodyHas legacyMarker collisionResult
            && bodyHas "AFTER" collisionResult
            && bodyHas "FAKE 0" collisionResult
            && not (bodyHas "status=timeout" collisionResult),
        checkV verbosity "wait cancel: caller detach leaves the command running, preserves shell state, and still publishes the result" $
          isNothing detachEarly
            && completed detachResult
            && bodyHas "detached-still-here" detachResult
            && not (bodyHas "status=timeout" detachResult)
            && not (bodyHas "<exited>" detachResult)
            && completed queuedDetachResult
            && bodyHas "queued-still-here" queuedDetachResult
            && not (bodyHas "status=timeout" queuedDetachResult)
            && not (bodyHas "<exited>" queuedDetachResult)
            && busPostId detachResult < busPostId queuedDetachResult,
        checkV verbosity "valid channel commands queue while an earlier command runs" $
          all (`elem` postsWhileSlow) [slowRequest, quickRequest]
            && not (any (isResultFor slowRequest) postsWhileSlow)
            && not (any (isResultFor quickRequest) postsWhileSlow),
        checkV verbosity "serialised results keep request order and do not cross-attribute" $
          busPostId slowResult < busPostId quickResult
            && busPostId slowRequest `elem` busPostThread slowResult
            && busPostId quickRequest `elem` busPostThread quickResult
            && bodyHas "slow-finished" slowResult
            && not (bodyHas "quick-after" slowResult)
            && bodyHas "quick-after" quickResult
            && not (bodyHas "slow-finished" quickResult),
        checkV verbosity "a failing command keeps its status and the next command succeeds" $
          completed rFail
            && bodyHas "command_exit=1" rFail
            && bodyHas "bad" rFail
            && completed rRecover
            && bodyHas "recovered-41" rRecover,
        checkV verbosity "all results share one pid, one start, and unique ids" $
          all (== Just pid) pids
            && length (nub resultIds) == length resultIds
            && all (uncurry correlated) (zip requests results),
        checkV verbosity "both identities can read every shared result" $
          all (`elem` allPosts) results
            && all (uncurry correlated) (zip requests results),
        checkV verbosity "exit is an explicit <exited> frame with the real code" $
          bodyHas "status=exit" rQuit
            && bodyHas "exit_code=7" rQuit
            && bodyHas "<exited> 7" rQuit
            && channelExitCode channelExit == ExitFailure 7
            && channelExitPid channelExit == Just pid
            && channelExitRoot channelExit == root
      ]

timeoutOracles :: FilePath -> Verbosity -> IO [Bool]
timeoutOracles scratchParent verbosity = do
  root <- freshRoot scratchParent 1
  done <- newEmptyMVar
  owner <-
    forkIO $
      try
        ( runBashChannel
            BashChannelConfig
              { bashChannelRoot = root,
                bashChannelWorkdir = Nothing,
                bashChannelName = "bash",
                bashChannelAddress = "bash",
                bashChannelTimeoutMs = 1000
              }
        )
        >>= putMVar done
  let cleanup = killThread owner
  flip finally cleanup $ do
    ready <- waitFor root ["bash", "alice"] (isReady . busPostBody)
    pid <- maybe (ioError (userError "missing bash pid")) pure (headerInt "pid=" (busPostBody ready))
    hang <- postBus root "bash" "alice" Nothing "sleep 5"
    queued <- postBus root "bash" "bob" Nothing "echo queued-should-not-run"
    hungResult <- waitFor root ["bash", "alice", "bob"] (isResultFor hang)
    queuedResult <- waitFor root ["bash", "alice", "bob"] (isResultFor queued)
    channelExit <- takeMVar done >>= either (throwIO :: SomeException -> IO ChannelExit) pure
    (psCode, psOutput, _) <- readProcessWithExitCode "ps" ["-p", show pid, "-o", "pid="] ""
    let bodyHas text post = text `T.isInfixOf` busPostBody post
    sequence
      [ checkV verbosity "a command exceeding the bound returns a timeout with an <exited> frame" $
          bodyHas "status=timeout" hungResult
            && bodyHas "timeout_ms=1000" hungResult
            && bodyHas "<exited>" hungResult
            && channelExitCode channelExit /= ExitSuccess,
        checkV verbosity "command cancel: queued request gets an explicit exit frame and never runs after shell termination" $
          bodyHas "status=exit" queuedResult
            && bodyHas "<exited>" queuedResult
            && not (bodyHas "queued-should-not-run" queuedResult),
        checkV verbosity "the timed-out shell process is gone" $
          null (words psOutput)
            && psCode /= ExitSuccess
            && channelExitPid channelExit == Just pid
      ]

cancellationOracles :: Verbosity -> IO [Bool]
cancellationOracles verbosity =
  bracket
    (startBash Nothing)
    (stopBash . fst)
    $ \(shell, startup) -> do
      sent <- sendBashCommand shell "sleep 5"
      threadDelay 100000
      cancelBashCommand shell
      outcome <- waitForShellExit shell ""
      let started = case startup of
            BashCompleted _ 0 -> True
            _ -> False
      sequence
        [ checkV verbosity "command cancel API terminates the running shell process group with an explicit exit outcome" $
            started
              && isNothing sent
              && case outcome of
                BashExited _ code -> code /= ExitSuccess
                BashCompleted {} -> False
        ]
  where
    waitForShellExit shell accumulated = do
      event <- receiveBashEvent shell
      case event of
        BashOutput output -> waitForShellExit shell (accumulated <> output)
        BashDone _ -> pure (BashCompleted accumulated 0)
        BashEventExited code -> pure (BashExited accumulated code)

freshRoot :: FilePath -> Int -> IO FilePath
freshRoot parent n = do
  createDirectoryIfMissing True parent
  let root = parent </> ("axioma-bash-" ++ show n)
  exists <- doesPathExist root
  if exists
    then freshRoot parent (n + 1)
    else do
      createDirectoryIfMissing False root
      writeFile (root </> "log.jsonl") ""
      pure root

waitFor :: FilePath -> [Text] -> (BusPost -> Bool) -> IO BusPost
waitFor root names predicate = go (1200 :: Int)
  where
    go 0 = ioError (userError ("timed out reading " ++ root </> "log.jsonl"))
    go remaining = do
      posts <- readBus root names
      case find predicate posts of
        Just post -> pure post
        Nothing -> threadDelay 100000 >> go (remaining - 1)

isReady :: Text -> Bool
isReady = T.isPrefixOf "BASH_READY "

isResultFor :: BusPost -> BusPost -> Bool
isResultFor request post =
  busPostFrom post == "bash"
    && busPostId request `elem` busPostThread post
    && ("request=" <> showText (busPostId request)) `T.isInfixOf` busPostBody post

headerInt :: Text -> Text -> Maybe Int
headerInt key body =
  listToMaybe
    [ value
    | word <- T.words body,
      key `T.isPrefixOf` word,
      Just value <- [readMaybe (T.unpack (T.drop (T.length key) word))]
    ]

showText :: (Show a) => a -> Text
showText = T.pack . show
