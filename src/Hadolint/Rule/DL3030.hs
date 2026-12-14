module Hadolint.Rule.DL3030 (forgotYumYesOption, installCmds, rule) where

import Data.Text (Text)
import Hadolint.Rule
import qualified Hadolint.Shell as Shell
import Language.Docker.Syntax


rule :: Rule Shell.ParsedShell
rule = dl3030 <> onbuild dl3030
{-# INLINEABLE rule #-}

dl3030 :: Rule Shell.ParsedShell
dl3030 = simpleRule code severity message check
  where
    code = "DL3030"
    severity = DLWarningC
    message = "Use the -y switch to avoid manual input `yum install -y <package>`"

    check (Run (RunArgs args _)) = foldArguments (Shell.noCommands forgotYumYesOption) args
    check _ = True
{-# INLINEABLE dl3030 #-}

installCmds :: [Text]
installCmds = ["install", "groupinstall", "localinstall"]

forgotYumYesOption :: Shell.Command -> Bool
forgotYumYesOption cmd =
  Shell.cmdHasArgs "yum" installCmds cmd && not (Shell.hasAnyFlag ["y", "assumeyes"] cmd)
