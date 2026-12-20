{-# LANGUAGE OverloadedStrings #-}

-- | A persistent bash shell and its free-agent channel owner.
--
-- One @bash --noprofile --norc@ process owns the channel. Commands from any
-- requester are executed in that same shell, so shell variables, functions,
-- directory, and environment persist across messages and identities. The owner
-- serialises commands: only the head of its queue is sent to the shell, and a
-- fresh per-command nonce frames the output boundary. The owner streams while
-- the active nonce is current and stops recognising that frame once it arrives,
-- so ordinary output cannot forge a completion status.
--
-- Process death is content: an exiting shell appends an @<exited> code@ frame
-- to its pending result. A command that exceeds @bashChannelTimeoutMs@ is
-- command-cancelled: the shell process group is terminated and the owner reports
-- a @timeout@ result with the same frame. This is distinct from a caller ceasing
-- to wait: a waiter may detach while the command continues, the shell and that
-- command are left running, and the result is still published when it finishes.
module Circuit.Repl.Bash
  ( -- * persistent shell
    BashProcess,
    bashPid,
    bashStarts,
    BashEvent (..),
    BashOutcome (..),
    startBash,
    sendBashCommand,
    receiveBashEvent,
    runBashCommand,
    cancelBashCommand,
    stopBash,

    -- * framing
    stepBashChunk,

    -- * channel owner
    BashChannelConfig (..),
    runBashChannel,
  )
where

import Circuit.Repl.Process (BusPost (..), ChannelExit (..), decodeBusPost)
import Control.Concurrent (Chan, forkIO, killThread, newChan, readChan, writeChan, writeList2Chan)
import Control.Exception (IOException, bracket, catch, finally, throwIO, try)
import Control.Monad (unless, void, when)
import Data.ByteString qualified as BS
import Data.Char (isDigit)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Unique (hashUnique, newUnique)
import GHC.Clock (getMonotonicTimeNSec)
import Numeric (showHex)
import System.Exit (ExitCode (..))
import System.IO (BufferMode (..), Handle, IOMode (ReadMode), hClose, hFlush, hSetBuffering, hSetEncoding, utf8, withBinaryFile)
import System.Process
  ( CreateProcess (..),
    ProcessHandle,
    StdStream (..),
    createProcess,
    getPid,
    getProcessExitCode,
    interruptProcessGroupOf,
    proc,
    readProcess,
    terminateProcess,
    waitForProcess,
  )
import System.Process qualified as Process
import System.Timeout (timeout)
import Text.Read (readMaybe)
import Prelude

-- | A persistent bash process and its independent input and output channels.
data BashProcess = BashProcess
  { bashInput :: Handle,
    bashOutput :: Handle,
    bashHandle :: ProcessHandle,
    bashEvents :: Chan BashEvent,
    bashActiveNonce :: IORef (Maybe Text),
    bashProcessPid :: Maybe Int,
    bashProcessStarts :: Int
  }

bashPid :: BashProcess -> Maybe Int
bashPid = bashProcessPid

bashStarts :: BashProcess -> Int
bashStarts = bashProcessStarts

-- | One shell output observation, command boundary with status, or death.
data BashEvent
  = BashOutput Text
  | BashDone Int
  | BashEventExited ExitCode
  deriving (Eq, Show)

-- | A complete command outcome.
data BashOutcome
  = BashCompleted Text Int
  | BashExited Text ExitCode
  deriving (Eq, Show)

-- | Start one persistent bash process. The startup probe runs @:@ so a failed
-- spawn is reported as an exit outcome before the owner advertises readiness.
startBash :: Maybe FilePath -> IO (BashProcess, BashOutcome)
startBash workdir = do
  (Just input, Just output, _, handle) <-
    createProcess
      (Process.shell "exec bash --noprofile --norc 2>&1")
        { cwd = workdir,
          std_in = CreatePipe,
          std_out = CreatePipe,
          std_err = Inherit,
          create_group = True
        }
  mapM_ (\h -> hSetEncoding h utf8 >> hSetBuffering h NoBuffering) [input, output]
  pid <- fmap fromIntegral <$> getPid handle
  events <- newChan
  activeNonce <- newIORef Nothing
  let shellProcess = BashProcess input output handle events activeNonce pid 1
  _ <- forkIO (outputReader output handle events activeNonce)
  startup <- runBashCommand shellProcess ":"
  pure (shellProcess, startup)

-- | Send one command without waiting for output. If the shell already exited,
-- the exit outcome is returned without writing to the pipe. Each command gets
-- a fresh nonce and status frame; the caller may stop waiting after this
-- returns, but the command keeps running and serialisation still requires
-- draining its outcome before sending the next direct command.
sendBashCommand :: BashProcess -> Text -> IO (Maybe BashOutcome)
sendBashCommand shell command = do
  existing <- getProcessExitCode (bashHandle shell)
  case existing of
    Just code -> pure (Just (BashExited "" code))
    Nothing -> do
      nonce <- freshBashNonce
      writeIORef (bashActiveNonce shell) (Just nonce)
      writeResult <-
        try $
          TIO.hPutStr (bashInput shell) (commandFrame nonce command)
            >> hFlush (bashInput shell)
      case writeResult of
        Left err -> do
          writeIORef (bashActiveNonce shell) Nothing
          code <- waitForProcess (bashHandle shell)
          pure (Just (BashExited (T.pack (show (err :: IOException))) code))
        Right () -> pure Nothing

-- | The command is evaluated in the persistent shell; the nonce-carrying
-- status line frames the output boundary so ordinary command output cannot
-- forge completion.
commandFrame :: Text -> Text -> Text
commandFrame nonce command =
  "eval "
    <> shellQuoteText command
    <> "\n__circuits_bash_status=$?\n"
    <> "printf '%s %d\\n' '"
    <> shellQuoteText nonce
    <> "' \"$__circuits_bash_status\"\n"

-- | Fresh 128-bit hex nonce drawn from OS entropy, with a unique/time fallback
-- only if @/dev/urandom@ cannot be read.
freshBashNonce :: IO Text
freshBashNonce = do
  entropy <- try @IOException (withBinaryFile "/dev/urandom" ReadMode readNonceBytes)
  case entropy of
    Right bytes | BS.length bytes == 16 -> pure (nonceText bytes)
    _ -> do
      now <- getMonotonicTimeNSec
      unique <- hashUnique <$> newUnique
      pure ("__CIRCUITS_REPL_BASH_" <> T.pack (show now) <> "_" <> T.pack (show unique) <> "__")
  where
    readNonceBytes handle = BS.hGet handle 16
    nonceText bytes =
      "__CIRCUITS_REPL_BASH_"
        <> T.pack (concatMap hexByte (BS.unpack bytes))
        <> "__"
    hexByte byte =
      let digits = showHex byte ""
       in if length digits == 1 then '0' : digits else digits

receiveBashEvent :: BashProcess -> IO BashEvent
receiveBashEvent = readChan . bashEvents

-- | Compatibility runner: send one command and accumulate through its nonce
-- frame. The caller serialises commands on the channel owner; a direct caller
-- must do the same.
runBashCommand :: BashProcess -> Text -> IO BashOutcome
runBashCommand shell command = do
  sent <- sendBashCommand shell command
  case sent of
    Just outcome -> pure outcome
    Nothing -> readOutcome shell ""

readOutcome :: BashProcess -> Text -> IO BashOutcome
readOutcome shell accumulated = do
  event <- receiveBashEvent shell
  case event of
    BashOutput chunk -> readOutcome shell (accumulated <> chunk)
    BashDone status -> pure (BashCompleted accumulated status)
    BashEventExited code -> pure (BashExited accumulated code)

-- | Stop the shell and its process group if it is still running.
stopBash :: BashProcess -> IO ()
stopBash shell = do
  existing <- getProcessExitCode (bashHandle shell)
  case existing of
    Just _ -> pure ()
    Nothing -> do
      terminateShell shell
      void (waitForProcess (bashHandle shell))
  closeQuietly (bashInput shell)
  closeQuietly (bashOutput shell)

-- | Cancel the running shell command by terminating the shell process group.
-- This destroys the shell and its session state; it is distinct from a caller
-- ceasing to wait for a result, which leaves the command and shell running.
cancelBashCommand :: BashProcess -> IO ()
cancelBashCommand = terminateShell

-- | Signal the whole process group so a foreground child (for example a long
-- sleep) cannot keep a timed-out shell alive.
terminateShell :: BashProcess -> IO ()
terminateShell shell = do
  _ <- try (interruptProcessGroupOf (bashHandle shell)) :: IO (Either IOException ())
  _ <- try (terminateProcess (bashHandle shell)) :: IO (Either IOException ())
  pure ()

outputReader :: Handle -> ProcessHandle -> Chan BashEvent -> IORef (Maybe Text) -> IO ()
outputReader handle process events activeNonce = do
  remaining <- loop ""
  emit remaining
  code <- waitForProcess process
  writeChan events (BashEventExited code)
  where
    loop pending = do
      next <- try (TIO.hGetChunk handle) :: IO (Either IOException Text)
      case next of
        Left _ -> pure pending
        Right chunk
          | T.null chunk -> pure pending
          | otherwise -> do
              active <- readIORef activeNonce
              case active of
                Nothing -> do
                  emit pending
                  emit chunk
                  loop ""
                Just nonce -> do
                  let (observations, pending') = stepBashChunk nonce pending chunk
                      done = any isDone observations
                  when done (writeIORef activeNonce Nothing)
                  writeList2Chan events observations
                  loop (if done then "" else pending')
    emit text = unless (T.null text) (writeChan events (BashOutput text))
    isDone (BashDone _) = True
    isDone _ = False

-- | Split received text on the active command nonce status frame, emitting
-- raw output before it and the decoded status at it. The longest suffix that
-- could still complete the active nonce is withheld; output containing other
-- markers or guesses is ordinary output. After the frame, trailing text is
-- emitted raw and the frame parser stops for that command.
stepBashChunk :: Text -> Text -> Text -> ([BashEvent], Text)
stepBashChunk nonce pending chunk = go [] (pending <> chunk)
  where
    go observations text = case T.breakOn nonce text of
      (before, rest)
        | T.null rest ->
            let keep = markerSuffixLength nonce text
                (output, remaining) = T.splitAt (T.length text - keep) text
             in (observations <> [BashOutput output | not (T.null output)], remaining)
        | otherwise ->
            let afterNonce = T.drop (T.length nonce) rest
                withBefore = observations <> [BashOutput before | not (T.null before)]
             in case parseFrameStatus afterNonce of
                  FrameIncomplete -> (withBefore, nonce <> afterNonce)
                  FrameNotFrame -> go (withBefore <> [BashOutput nonce]) afterNonce
                  FrameMatch status after ->
                    ( withBefore
                        <> [BashDone status]
                        <> [BashOutput after | not (T.null after)],
                      ""
                    )

data FrameStatus
  = FrameMatch Int Text
  | FrameIncomplete
  | FrameNotFrame

parseFrameStatus :: Text -> FrameStatus
parseFrameStatus text
  | T.null text = FrameIncomplete
  | otherwise = case T.uncons text of
      Just (' ', rest) -> case T.breakOn "\n" rest of
        (_, restLine) | T.null restLine -> FrameIncomplete
        (statusText, restLine)
          | not (T.null statusText) && T.all isDigit statusText ->
              case readMaybe (T.unpack statusText) of
                Just status -> FrameMatch status (T.drop 1 restLine)
                Nothing -> FrameNotFrame
          | otherwise -> FrameNotFrame
      _ -> FrameNotFrame

markerSuffixLength :: Text -> Text -> Int
markerSuffixLength marker pending = go (min (T.length pending) (T.length marker - 1))
  where
    go k
      | k <= 0 = 0
      | T.takeEnd k pending == T.take k marker = k
      | otherwise = go (k - 1)

-- | Configuration for one persistent bash channel owner.
data BashChannelConfig = BashChannelConfig
  { bashChannelRoot :: FilePath,
    bashChannelWorkdir :: Maybe FilePath,
    bashChannelName :: Text,
    bashChannelAddress :: Text,
    -- | Command-cancellation timeout in milliseconds. Expiry terminates the
    -- shell process group and reports a timeout result with an exit frame; a
    -- waiter that stops waiting for the result does not affect this timeout.
    bashChannelTimeoutMs :: Int
  }

data PendingRequest = PendingRequest
  { pendingPost :: BusPost,
    pendingOutput :: Text
  }

data BashAction
  = BashWatchLine Text
  | BashWatchError IOException
  | BashProcessEvent BashEvent

-- | Own one persistent shell and one channel subscription. Requests are
-- committed strictly in log order; only the active request is sent to the
-- shell, and later requests queue until its nonce frame returns. Results are
-- addressed to the requester and the channel address, threaded to the request.
-- A command that exceeds @bashChannelTimeoutMs@ is command-cancelled: the shell
-- process group is terminated and the active request reports a @timeout@
-- result carrying the @<exited> code@ frame; queued requests report exit frames
-- because the shell session state is gone. A waiter that stops reading the bus
-- only detaches from waiting and does not cancel the command or shell.
runBashChannel :: BashChannelConfig -> IO ChannelExit
runBashChannel config =
  bracket
    (startBusWatch (bashChannelRoot config) (bashChannelAddress config))
    stopBusWatch
    $ \watch ->
      bracket
        (startBash (bashChannelWorkdir config))
        (stopBash . fst)
        $ \(shell, startup) -> case startup of
          BashExited output code -> do
            _ <-
              postChannelPost
                (bashChannelRoot config)
                [bashChannelAddress config]
                (bashChannelName config)
                Nothing
                (startupBody "startup_exit" shell output code)
            pure (ChannelExit code (bashPid shell) (bashChannelRoot config))
          BashCompleted _ _ -> do
            let ready =
                  "BASH_READY pid="
                    <> pidText shell
                    <> " starts=1 channel="
                    <> bashChannelAddress config
                    <> "\n"
            _ <-
              postChannelPost
                (bashChannelRoot config)
                [bashChannelAddress config]
                (bashChannelName config)
                Nothing
                ready
            requestLoop config watch shell

requestLoop :: BashChannelConfig -> (Handle, ProcessHandle) -> BashProcess -> IO ChannelExit
requestLoop config watch shell = do
  let (watchOutput, _) = watch
  actions <- newChan
  watchThread <- forkIO (watchActions watchOutput actions)
  eventThread <- forkIO (eventActions shell actions)
  finally
    (loop actions [] "" False Nothing)
    (mapM_ killThread [watchThread, eventThread])
  where
    timeoutMicros = max 1 (bashChannelTimeoutMs config) * 1000

    loop actions pending unsolicited timedOut deadline = do
      next <- nextAction actions timedOut deadline
      case next of
        Nothing -> do
          unless timedOut (cancelBashCommand shell)
          loop actions pending unsolicited True Nothing
        Just action -> case action of
          BashWatchError err -> throwIO err
          BashWatchLine line -> do
            if timedOut
              then loop actions pending unsolicited timedOut deadline
              else case decodeBusPost line of
                Left err -> do
                  putStrLn ("bash-channel: ignored non-JSON watch output: " ++ T.unpack err)
                  loop actions pending unsolicited timedOut deadline
                Right post
                  | busPostFrom post == bashChannelName config ->
                      loop actions pending unsolicited timedOut deadline
                  | otherwise -> do
                      let command = T.stripEnd (busPostBody post)
                      if T.null (T.strip command)
                        then do
                          postImmediate config shell post "protocol_error" "expected one non-empty bash command per post"
                          loop actions pending unsolicited timedOut deadline
                        else case pending of
                          [] -> do
                            sent <- sendBashCommand shell command
                            case sent of
                              Just (BashCompleted output status) -> do
                                postResult config shell post "completed" (Just status) Nothing output
                                loop actions [] unsolicited False Nothing
                              Just (BashExited output code) -> do
                                postExit config shell [PendingRequest post output] False code
                                flushUnsolicited config shell unsolicited
                                pure (ChannelExit code (bashPid shell) (bashChannelRoot config))
                              Nothing -> do
                                now <- monotonicMicros
                                loop actions [PendingRequest post ""] unsolicited False (Just (now + fromIntegral timeoutMicros))
                          queued -> do
                            loop actions (queued <> [PendingRequest post ""]) unsolicited timedOut deadline
          BashProcessEvent (BashOutput output) ->
            case pending of
              [] -> do
                let (complete, remaining) = splitLines (unsolicited <> output)
                postUnsolicited config shell complete
                loop actions pending remaining timedOut deadline
              current : rest ->
                loop actions (current {pendingOutput = pendingOutput current <> output} : rest) unsolicited timedOut deadline
          BashProcessEvent (BashDone status) ->
            case pending of
              [] -> do
                flushUnsolicited config shell unsolicited
                postUnsolicitedOutcome config shell "unsolicited_boundary" ""
                loop actions [] "" timedOut deadline
              current : rest -> do
                postResult config shell (pendingPost current) "completed" (Just status) Nothing (pendingOutput current)
                case rest of
                  [] -> loop actions [] unsolicited False Nothing
                  nextRequest : rest' -> do
                    sent <- sendBashCommand shell (T.stripEnd (busPostBody (pendingPost nextRequest)))
                    case sent of
                      Just (BashCompleted output code) -> do
                        postResult config shell (pendingPost nextRequest) "completed" (Just code) Nothing output
                        loop actions rest' unsolicited False Nothing
                      Just (BashExited output code) -> do
                        postExit config shell (nextRequest {pendingOutput = output} : rest') False code
                        flushUnsolicited config shell unsolicited
                        pure (ChannelExit code (bashPid shell) (bashChannelRoot config))
                      Nothing -> do
                        now <- monotonicMicros
                        loop actions (nextRequest : rest') unsolicited False (Just (now + fromIntegral timeoutMicros))
          BashProcessEvent (BashEventExited code) -> do
            flushUnsolicited config shell unsolicited
            postExit config shell pending timedOut code
            pure (ChannelExit code (bashPid shell) (bashChannelRoot config))

    nextAction actions timedOut deadline = do
      case (timedOut, deadline) of
        (False, Just deadlineAt) -> do
          now <- monotonicMicros
          if now >= deadlineAt
            then pure Nothing
            else do
              let remaining = fromIntegral (deadlineAt - now) :: Int
              timeout remaining (readChan actions)
        _ -> Just <$> readChan actions

postResult :: BashChannelConfig -> BashProcess -> BusPost -> Text -> Maybe Int -> Maybe (Text, Int) -> Text -> IO ()
postResult config shell request status commandExit timeoutInfo output = do
  let header =
        resultHeader shell request status
          <> maybe "" (\n -> " command_exit=" <> showText n) commandExit
          <> maybe "" (\(label, n) -> " " <> label <> "=" <> showText n) timeoutInfo
  void $
    postChannelPost
      (bashChannelRoot config)
      (resultRecipients config request)
      (bashChannelName config)
      (Just (busPostId request))
      (header <> "\n" <> output)

postImmediate :: BashChannelConfig -> BashProcess -> BusPost -> Text -> Text -> IO ()
postImmediate config shell request status = postResult config shell request status Nothing Nothing

-- | Finish a dead shell. The active request (index 0) of a timeout cancellation
-- is a timeout result with the configured bound; any queued requests get exit
-- results with the same explicit @<exited>@ frame because the shell state is
-- gone. Non-timeout death marks every pending request as an exit.
postExit :: BashChannelConfig -> BashProcess -> [PendingRequest] -> Bool -> ExitCode -> IO ()
postExit config shell pending timedOut code =
  mapM_ postOne (zip [0 :: Int ..] pending)
  where
    postOne (index, request)
      | timedOut && index == 0 =
          postResult
            config
            shell
            (pendingPost request)
            "timeout"
            Nothing
            (Just ("timeout_ms", bashChannelTimeoutMs config))
            (withExitFrame (pendingOutput request) code)
      | otherwise =
          let header =
                resultHeader shell (pendingPost request) "exit"
                  <> " exit_code="
                  <> exitCodeText code
              body = header <> "\n" <> withExitFrame (pendingOutput request) code
           in postBashRaw config (resultRecipients config (pendingPost request)) (bashChannelName config) (Just (busPostId (pendingPost request))) body

postUnsolicited :: BashChannelConfig -> BashProcess -> Text -> IO ()
postUnsolicited config shell output =
  unless (T.null (T.strip output)) (postUnsolicitedOutcome config shell "unsolicited_output" output)

flushUnsolicited :: BashChannelConfig -> BashProcess -> Text -> IO ()
flushUnsolicited = postUnsolicited

postUnsolicitedOutcome :: BashChannelConfig -> BashProcess -> Text -> Text -> IO ()
postUnsolicitedOutcome config shell status output = do
  _ <-
    postChannelPost
      (bashChannelRoot config)
      [bashChannelAddress config]
      (bashChannelName config)
      Nothing
      ( "BASH_UNSOLICITED status="
          <> status
          <> " pid="
          <> pidText shell
          <> " starts=1\n"
          <> output
      )
  pure ()

resultHeader :: BashProcess -> BusPost -> Text -> Text
resultHeader shell request status =
  "BASH_RESULT request="
    <> showText (busPostId request)
    <> " requester="
    <> busPostFrom request
    <> " thread="
    <> showText (fromMaybe (busPostId request) (safeHead (busPostThread request)))
    <> " status="
    <> status
    <> " pid="
    <> pidText shell
    <> " starts=1"

resultRecipients :: BashChannelConfig -> BusPost -> [Text]
resultRecipients config request =
  dedupe (busPostFrom request : [bashChannelAddress config])

startupBody :: Text -> BashProcess -> Text -> ExitCode -> Text
startupBody status shell output code =
  "BASH_RESULT status="
    <> status
    <> " pid="
    <> pidText shell
    <> " starts=1 exit_code="
    <> exitCodeText code
    <> "\n"
    <> withExitFrame output code

withExitFrame :: Text -> ExitCode -> Text
withExitFrame output code =
  output
    <> (if T.null output || T.isSuffixOf "\n" output then "" else "\n")
    <> "<exited> "
    <> exitCodeText code
    <> "\n"

postChannelPost :: FilePath -> [Text] -> Text -> Maybe Int -> Text -> IO BusPost
postChannelPost root recipients from thread body = do
  output <-
    readProcess
      "free-agent"
      ( [ "bus",
          "post",
          "--root",
          root,
          "--from",
          T.unpack from
        ]
          ++ concatMap (\recipient -> ["--to", T.unpack recipient]) recipients
          ++ maybe [] (\i -> ["--edge", show i]) thread
      )
      (T.unpack body)
  case decodeBusPost (T.pack output) of
    Left err -> ioError (userError ("cannot decode free-agent post: " ++ T.unpack err ++ ": " ++ output))
    Right post -> pure post

postBashRaw :: BashChannelConfig -> [Text] -> Text -> Maybe Int -> Text -> IO ()
postBashRaw config recipients from thread body =
  void (postChannelPost (bashChannelRoot config) recipients from thread body)

watchActions :: Handle -> Chan BashAction -> IO ()
watchActions output actions = do
  next <- try (TIO.hGetLine output) :: IO (Either IOException Text)
  case next of
    Left err -> writeChan actions (BashWatchError err)
    Right line -> do
      writeChan actions (BashWatchLine line)
      watchActions output actions

eventActions :: BashProcess -> Chan BashAction -> IO ()
eventActions shell actions = do
  event <- receiveBashEvent shell
  writeChan actions (BashProcessEvent event)
  eventActions shell actions

splitLines :: Text -> (Text, Text)
splitLines text =
  let (complete, rest) = T.breakOnEnd "\n" text
   in if T.null complete then ("", rest) else (complete, rest)

startBusWatch :: FilePath -> Text -> IO (Handle, ProcessHandle)
startBusWatch root channel = do
  (Nothing, Just output, _, handle) <-
    createProcess
      (proc "free-agent" ["bus", "watch", "--root", root, T.unpack channel])
        { std_out = CreatePipe,
          std_err = Inherit
        }
  hSetEncoding output utf8
  pure (output, handle)

stopBusWatch :: (Handle, ProcessHandle) -> IO ()
stopBusWatch (output, handle) = do
  existing <- getProcessExitCode handle
  when (isNothing existing) (terminateProcess handle)
  closeQuietly output

monotonicMicros :: IO Integer
monotonicMicros = (`div` 1000) . fromIntegral <$> getMonotonicTimeNSec

shellQuoteText :: Text -> Text
shellQuoteText value = "'" <> T.concatMap escape value <> "'"
  where
    escape '\'' = "'\\''"
    escape c = T.singleton c

pidText :: BashProcess -> Text
pidText = maybe "unknown" showText . bashPid

exitCodeText :: ExitCode -> Text
exitCodeText ExitSuccess = "0"
exitCodeText (ExitFailure n) = showText n

showText :: (Show a) => a -> Text
showText = T.pack . show

safeHead :: [a] -> Maybe a
safeHead [] = Nothing
safeHead (x : _) = Just x

dedupe :: [Text] -> [Text]
dedupe = foldl (\acc value -> if value `elem` acc then acc else acc <> [value]) []

closeQuietly :: Handle -> IO ()
closeQuietly handle = hClose handle `catch` \(_ :: IOException) -> pure ()
