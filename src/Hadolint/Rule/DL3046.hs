module Hadolint.Rule.DL3046 (forgotFlagL, rule) where

import qualified Data.Text as Text
import Hadolint.Rule
import Hadolint.Shell (ParsedShell)
import qualified Hadolint.Shell as Shell
import Language.Docker.Syntax (Instruction (..), RunArgs (..))


rule :: Rule ParsedShell
rule = dl3046 <> onbuild dl3046
{-# INLINEABLE rule #-}

dl3046 :: Rule ParsedShell
dl3046 = simpleRule code severity message check
  where
    code = "DL3046"
    severity = DLWarningC
    message = "`useradd` without flag `-l` and high UID will result in excessively large Image."

    check (Run (RunArgs args _)) = foldArguments (Shell.noCommands forgotFlagL) args
    check _ = True
{-# INLINEABLE dl3046 #-}

forgotFlagL :: Shell.Command -> Bool
forgotFlagL cmd@(Shell.Command name _ _) =
  name == "useradd" && not hasLFlag && hasUFlag && hasLongUID
  where
    hasLFlag = Shell.hasAnyFlag ["l", "no-log-init"] cmd
    hasUFlag = Shell.hasAnyFlag ["u", "uid"] cmd
    hasLongUID = any ((> 5) . Text.length) (Shell.getFlagArg "u" cmd)
