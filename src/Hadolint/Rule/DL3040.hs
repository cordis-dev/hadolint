module Hadolint.Rule.DL3040 (rule, uncleaned) where

import Data.Text (Text)
import Hadolint.Rule
import Hadolint.Shell qualified as Shell
import Hadolint.Utils qualified as Utils
import Language.Docker.Syntax

rule :: Rule Shell.ParsedShell
rule = dl3040 <> onbuild dl3040
{-# INLINEABLE rule #-}

dl3040 :: Rule Shell.ParsedShell
dl3040 = simpleRule code severity message check
  where
    code = "DL3040"
    severity = DLWarningC
    message = "`dnf clean all` missing after dnf command."

    check (Run (RunArgs args flags))
      | foldArguments (null . uncleaned) args = True
      | Utils.hasCacheOrTmpfsMountWith "/var/cache/libdnf5" flags = True
      | Utils.hasCacheOrTmpfsMountWith ".cache/libdnf5" flags = True
      | otherwise = False
    check _ = True
{-# INLINEABLE dl3040 #-}

-- | The dnf variants that install something and never clean up after it.
uncleaned :: Shell.ParsedShell -> [Text]
uncleaned args =
  [ cmdName
    | cmdName <- ["dnf", "microdnf"],
      not (Shell.isCleanedUp (installs cmdName) (cleans cmdName) args)
  ]
  where
    installs cmdName = Shell.cmdHasArgs cmdName installCmds
    cleans cmdName cmd =
      Shell.cmdHasAllArgs cmdName ["clean", "all"] cmd
        || Shell.isRecursiveRemoval
          ["/var/cache/libdnf5", "/var/cache/libdnf5/", "/var/cache/libdnf5/*", "/var/cache/libdnf5*"]
          cmd
    installCmds = ["install", "in", "upgrade", "up", "upgrade-minimal", "up-min", "reinstall", "rei"]
