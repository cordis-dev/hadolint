module Hadolint.Fix.PackageIndex
  ( canRemoveAptLists,
    needsApkIndex,
  )
where

import Control.Applicative ((<|>))
import Data.List (mapAccumL)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Hadolint.Rule (foldArguments)
import qualified Hadolint.Rule.DL3019 as DL3019
import qualified Hadolint.Shell as Shell
import qualified Hadolint.Utils as Utils
import Language.Docker.Syntax
import ShellCheck.AST (pattern T_SimpleCommand)

-- | Whether the @RUN@ at the given line can remove the apt lists at its end. It
-- has to be the one that installs the packages, and no later command may count
-- on the lists before the stage updates them again.
canRemoveAptLists :: Linenumber -> [InstructionPos Shell.ParsedShell] -> Bool
canRemoveAptLists line dockerfile =
  any installs cleanedUp
    && not (isNeededLater updates needsLists line dockerfile)
  where
    cleanedUp = concat [commandsOf instruction | InstructionPos {..} <- dockerfile, lineNumber == line]

    updates cmd = usesApt cmd && "update" `elem` wordsOf cmd
    installs cmd = usesApt cmd && any (`elem` installCmds) (wordsOf cmd)
    installCmds = ["install", "upgrade", "dist-upgrade", "full-upgrade", "build-dep"]

    needsLists cmd = (usesApt cmd && not (onlyCleans cmd)) || runsScript cmd
    onlyCleans cmd =
      any (`elem` ["autoclean", "autoremove", "clean", "purge", "remove"]) (wordsOf cmd)
        && not (installs cmd)
    usesApt = any (`elem` aptPrograms) . wordsOf
    aptPrograms =
      [ "apt",
        "apt-cache",
        "apt-fast",
        "apt-get",
        "aptitude",
        "gdebi",
        "mk-build-deps",
        "nala",
        "rosdep",
        "tasksel"
      ]

-- | Whether a later command counts on the package index that @apk add --update@
-- stores in the given @RUN@. With @--no-cache@, apk would not store it.
needsApkIndex :: Linenumber -> [InstructionPos Shell.ParsedShell] -> Shell.ParsedShell -> Bool
needsApkIndex line dockerfile script =
  case dropWhile (not . storesIndex) (commandsIn script) of
    [] -> False
    -- the other `apk add` of this `RUN` get `--no-cache`, too
    _ : later ->
      any (\command -> needsIndex command && not (DL3019.forgotCacheOption command)) later
        || isNeededLater updates needsIndex line dockerfile
  where
    storesIndex command = DL3019.forgotCacheOption command && updatesItself command
    updates command =
      usesApk ["update"] command
        || (updatesItself command && usesApk ["add", "upgrade"] command && not (Shell.hasFlag "no-cache" command))
    needsIndex command =
      runsScript command
        || (usesApk ["add", "fetch", "fix", "upgrade"] command && not (updatesItself command || Shell.hasFlag "no-cache" command))
    updatesItself = Shell.hasAnyFlag ["U", "update", "update-cache"]
    usesApk operations command = "apk" `elem` wordsOf command && any (`elem` operations) (wordsOf command)

-- | Whether a command after the @RUN@ at the given line, in its stage or one
-- based on it, needs the package index before another command updates it.
isNeededLater ::
  (Shell.Command -> Bool) ->
  (Shell.Command -> Bool) ->
  Linenumber ->
  [InstructionPos Shell.ParsedShell] ->
  Bool
isNeededLater updates needsIndex line dockerfile = any needsIndex commandsBeforeUpdate
  where
    commandsBeforeUpdate = concat (snd (mapAccumL step (Utils.noStages, False) dockerfile))

    step (stages, updated) InstructionPos {..}
      | From from <- instruction = ((Utils.enterStage from stages, False), [])
      | lineNumber == line = ((Utils.flagStage stages, False), [])
      | Utils.isStageFlagged stages && not updated = ((stages, not (null update)), before)
      | otherwise = ((stages, updated), [])
      where
        (before, update) = break updates (commandsOf instruction)

commandsOf :: Instruction Shell.ParsedShell -> [Shell.Command]
commandsOf (Run (RunArgs args _)) = foldArguments commandsIn args
commandsOf (OnBuild instruction) = commandsOf instruction
commandsOf _ = []

-- | Like 'Shell.presentCommands', but with those whose name has a variable.
commandsIn :: Shell.ParsedShell -> [Shell.Command]
commandsIn = mapMaybe toCommand . Shell.findCommandsInResult . Shell.parsed
  where
    toCommand token = Shell.toCommand token <|> withVariableName token
    withVariableName token@(T_SimpleCommand _ _ (word : _)) =
      Just (Shell.Command (Text.pack (concat (Shell.simplify word))) args (Shell.getAllFlags args))
      where
        args = Shell.extractAllArgs token
    withVariableName _ = Nothing

-- | A script can install packages, too, and so can any program outside of the
-- usual directories or with a variable for a name.
runsScript :: Shell.Command -> Bool
runsScript cmd =
  case withoutWrapper (wordsOf cmd) of
    program : args ->
      ".sh" `Text.isSuffixOf` program
        || "/" `Text.isInfixOf` program
        || "${" `Text.isPrefixOf` program
        || (program `elem` [".", "source"] && any (Text.isSuffixOf ".sh") args)
        || (program `elem` Shell.heredocShells && (any (Text.isSuffixOf ".sh") args || runsUnknownCode args))
    [] -> False
  where
    withoutWrapper ("sudo" : args) =
      withoutWrapper (dropAssignments (Shell.dropLeadingOptions ["-g", "--group", "-u", "--user"] args))
    -- the first argument is the duration
    withoutWrapper ("timeout" : args) =
      withoutWrapper (drop 1 (Shell.dropLeadingOptions ["-k", "--kill-after", "-s", "--signal"] args))
    withoutWrapper (wrapper : args)
      | wrapper `elem` ["nice", "nohup", "time"] = withoutWrapper (Shell.dropLeadingOptions ["-n"] args)
    withoutWrapper ("env" : args) =
      withoutWrapper (dropAssignments (Shell.dropLeadingOptions ["-u"] args))
    withoutWrapper args = args

    dropAssignments = dropWhile ("=" `Text.isInfixOf`)

    -- a file, the standard input, or e.g. `-c "$(curl ...)"`
    runsUnknownCode args =
      case dropWhile (not . isInline) args of
        [] -> True
        _ : script ->
          any ("${" `Text.isPrefixOf`) (take 1 script)
            || any runsScript (commandsIn (Shell.parseShell (Text.unwords script)))
    isInline arg = "-" `Text.isPrefixOf` arg && "c" `Text.isSuffixOf` arg

-- | An argument can be a script itself, e.g. of @bash -c@.
wordsOf :: Shell.Command -> [Text]
wordsOf cmd = map programName (concatMap Text.words (Shell.name cmd : Shell.getArgs cmd))
  where
    programName word = fromMaybe word (listToMaybe (mapMaybe (`Text.stripPrefix` word) systemDirectories))
    -- without those in `/usr/local`, where images put their own scripts
    systemDirectories = ["/bin/", "/sbin/", "/usr/bin/", "/usr/sbin/"]
