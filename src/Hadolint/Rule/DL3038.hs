module Hadolint.Rule.DL3038 (forgotDnfYesOption, installCmds, rule) where

import Data.Text (Text)
import Hadolint.Rule
import qualified Hadolint.Shell as Shell
import Language.Docker.Syntax


rule :: Rule Shell.ParsedShell
rule = dl3038 <> onbuild dl3038
{-# INLINEABLE rule #-}

dl3038 :: Rule Shell.ParsedShell
dl3038 = simpleRule code severity message check
  where
    code = "DL3038"
    severity = DLWarningC
    message = "Use the -y switch to avoid manual input `dnf install -y <package>`"

    check (Run (RunArgs args _)) = foldArguments (Shell.noCommands forgotDnfYesOption) args
    check _ = True
{-# INLINEABLE dl3038 #-}

installCmds :: [Text]
installCmds = ["install", "groupinstall", "localinstall"]

forgotDnfYesOption :: Shell.Command -> Bool
forgotDnfYesOption cmd =
  Shell.cmdsHaveArgs ["dnf", "microdnf"] installCmds cmd
    && not (Shell.hasAnyFlag ["y", "assumeyes"] cmd)
