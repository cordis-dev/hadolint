module Hadolint.Rule.DL3034 (forgotZypperYesOption, rule) where

import Data.Text (Text)
import Hadolint.Rule
import qualified Hadolint.Shell as Shell
import Language.Docker.Syntax


rule :: Rule Shell.ParsedShell
rule = dl3034 <> onbuild dl3034
{-# INLINEABLE rule #-}

dl3034 :: Rule Shell.ParsedShell
dl3034 = simpleRule code severity message check
  where
    code = "DL3034"
    severity = DLWarningC
    message = "Non-interactive switch missing from `zypper` command: `zypper install -y`"

    check (Run (RunArgs args _)) = foldArguments (Shell.noCommands forgotZypperYesOption) args
    check _ = True
{-# INLINEABLE dl3034 #-}

installCmds :: [Text]
installCmds =
  [ "install",
    "in",
    "remove",
    "rm",
    "source-install",
    "si",
    "patch"
  ]

forgotZypperYesOption :: Shell.Command -> Bool
forgotZypperYesOption cmd =
  Shell.cmdHasArgs "zypper" installCmds cmd
    && not (Shell.hasAnyFlag ["non-interactive", "no-confirm", "y"] cmd)
    && "n" `notElem` map Shell.arg (Shell.getAllFlags globalOptions)
  where
    -- after the subcommand, `-n` is short for `--name`
    globalOptions = takeWhile ((`notElem` installCmds) . Shell.arg) (Shell.arguments cmd)
