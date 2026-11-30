-- SPDX-License-Identifier: LGPL-2.1-or-later

module Main (main) where

import Control.Concurrent (myThreadId)
import Control.Exception (Handler(..), IOException, bracket, catches, throwTo)
import Control.Monad (void)
import Data.Maybe (listToMaybe)
import SimpleCmdArgs
import System.Exit (ExitCode(..), die)
import System.Posix.Signals (Handler(CatchOnce), Signal, installHandler, sigHUP, sigTERM)

import Enter (enterSession)
import Paths_workcell (version)
import Run (Options(..), runWorkcell, NetworkMode(..))
import Sandbox (NetworkSetupFailure)
import Session (listSessions)

data Mode
  = List
  | Enter Bool (Maybe String) Bool [String]
  | Run Options

main :: IO ()
main =
  simpleCmdArgs (Just version) "workcell"
  "Run tools inside bwrap with an isolated home and writable project" $
  execute <$> mode
  where
    execute action = withTermination (dispatch action) `catches`
      [Handler $ \err -> die $ "workcell: " ++ show (err :: IOException),
       Handler $ \err -> die $ "workcell: " ++ show (err :: NetworkSetupFailure)]
    dispatch action =
      case action of
        List -> listSessions
        Enter dry ident root cmd -> enterSession dry ident root cmd
        Run opts -> runWorkcell opts

mode :: Parser Mode
mode =
  flagLongWith' List "list" "List active workcells in this PID namespace"
  <|>
  (sessionMode
   <*> switchLongWith "dryrun" "Print the command without running it"
   <*> many (strArg "[SESSION] [--] COMMAND ARG..."))

-- Share the positional parser so a bare command can use the default run mode.
sessionMode :: Parser (Bool -> [String] -> Mode)
sessionMode =
  (flagLongWith' enter "enter" "Enter an active workcell without sudo"
   <*> switchLongWith "root" "Enter as root inside the workcell")
  <|>
  (flagLongWith run run "run" "Run workcell [default command]" <*> options)
  where
    enter root dry args = Enter dry (listToMaybe args) root (drop 1 args)
    run opts dry args = Run (opts dry args)

-- Turn termination and hangup into exceptions so session/helper brackets
-- can clean up.
withTermination :: IO a -> IO a
withTermination action =
  withSignal sigTERM 143 $ withSignal sigHUP 129 action
  where
    withSignal :: Signal -> Int -> IO a -> IO a
    withSignal signal code inner = do
      thread <- myThreadId
      bracket (installHandler signal (CatchOnce $ throwTo thread $ ExitFailure code) Nothing)
        (\previous -> void (installHandler signal previous Nothing)) $ const inner

options :: Parser (Bool -> [String] -> Options)
options = Options
  <$> optional (strOptionWith 'p' "project" "DIR[:(ro|rw|O)]" "Project access (default: rw; :O for temporary overlay; directory defaults to cwd, excluding HOME and ancestors)")
  <*> optional (strOptionWith 'H' "home" "DIR" "Persistent writable home (created if missing)")
  <*> many (strOptionWith 'v' "volume" "SOURCE[:DEST][:(ro|rw|O)]" "Extra mount (:O for temporary directory overlay; default: same path, read-only)")
  <*> many (strOptionWith 'e' "env" "KEY[=VALUE]" "Set or pass through an environment variable")
  <*> switchLongWith "wayland" "Expose the Wayland display socket for graphical applications"
  <*> switchLongWith "x11" "Expose the local X11 display socket and authentication file"
  <*> switchLongWith "dbus" "Expose the desktop D-Bus session socket (unfiltered)"
  <*> switchLongWith "share-processes" "Share enclosing processes and /proc instead of isolating them"
  <*> switchLongWith "share-filesystem" "Expose the enclosing filesystem read-only, retaining isolated home"
  <*> optional (flagLongWith' HostNetwork "network-host" "Use host networking" <|>
                flagLongWith' NoNetwork "network-none" "Disable networking except private loopback" <|>
                flagLongWith' PrivateNetwork "network-private" "Use a private pasta network (attempted by default)")
