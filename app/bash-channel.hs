{-# LANGUAGE OverloadedStrings #-}

-- | Run one persistent bash shell behind a free-agent channel.
module Main (main) where

import Circuit.Repl.Bash
import Circuit.Repl.Process (ChannelExit (..))
import Data.Text (Text)
import Options.Applicative
import System.Exit (ExitCode (..), exitWith)
import Prelude

data Options = Options
  { optionRoot :: FilePath,
    optionWorkdir :: Maybe FilePath,
    optionName :: Text,
    optionChannel :: Text,
    optionTimeoutMs :: Int
  }

options :: Parser Options
options =
  Options
    <$> strOption (long "root" <> metavar "DIR" <> help "existing scratch free-agent bus root")
    <*> optional (strOption (long "cwd" <> metavar "DIR" <> help "working directory for the persistent shell"))
    <*> strOption (long "name" <> metavar "NAME" <> value "bash" <> showDefault <> help "owner identity on the channel")
    <*> strOption (long "channel" <> metavar "NAME" <> value "bash" <> showDefault <> help "shared command and result channel")
    <*> option auto (long "timeout-ms" <> metavar "MS" <> value 60000 <> showDefault <> help "per-command cancellation timeout in milliseconds (kills the shell process group on expiry)")

parserInfo :: ParserInfo Options
parserInfo =
  info
    (options <**> helper)
    ( fullDesc
        <> progDesc "Serialise channel commands into one persistent real bash shell"
        <> header "bash-channel — persistent bash bus channel"
    )

main :: IO ()
main = do
  opts <- execParser parserInfo
  exit <-
    runBashChannel
      BashChannelConfig
        { bashChannelRoot = optionRoot opts,
          bashChannelWorkdir = optionWorkdir opts,
          bashChannelName = optionName opts,
          bashChannelAddress = optionChannel opts,
          bashChannelTimeoutMs = optionTimeoutMs opts
        }
  putStrLn $
    "BASH_EXIT pid="
      ++ maybe "unknown" show (channelExitPid exit)
      ++ " code="
      ++ show (channelExitCode exit)
      ++ " log="
      ++ channelExitRoot exit
      ++ "/log.jsonl"
  case channelExitCode exit of
    ExitSuccess -> pure ()
    code -> exitWith code
