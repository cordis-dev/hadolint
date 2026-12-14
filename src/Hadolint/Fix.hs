module Hadolint.Fix
  ( Fix (..),
    applyFixes,
    findFixes,
  )
where

import Control.Monad (guard)
import Data.Char (isSpace)
import Data.Foldable (toList)
import qualified Data.Map as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Hadolint.Fix.PackageIndex (canRemoveAptLists, needsApkIndex)
import Hadolint.Fix.RunSource
import Hadolint.Rule (CheckFailure (..), Failures, RuleCode, dropQuotes, foldArguments)
import qualified Hadolint.Rule.DL3014 as DL3014
import qualified Hadolint.Rule.DL3019 as DL3019
import qualified Hadolint.Rule.DL3030 as DL3030
import qualified Hadolint.Rule.DL3034 as DL3034
import qualified Hadolint.Rule.DL3038 as DL3038
import qualified Hadolint.Rule.DL3040 as DL3040
import qualified Hadolint.Rule.DL3042 as DL3042
import qualified Hadolint.Rule.DL3046 as DL3046
import Hadolint.Shell (Command (..), ParsedShell)
import qualified Hadolint.Shell as Shell
import qualified Hadolint.Utils as Utils
import Language.Docker.Syntax
import qualified ShellCheck.ASTLib

data Fix = Fix {failure :: CheckFailure, edits :: [Edit]}

applyFixes :: [Fix] -> Text -> Text
applyFixes = applyEdits . concatMap edits

-- | The failures that can be fixed without changing what the image does, or
-- breaking its build.
findFixes :: Text -> [InstructionPos ParsedShell] -> Failures -> [Fix]
findFixes source dockerfile failures
  | any (hasOtherEscape . instruction) dockerfile = []
  | otherwise = mapMaybe fixFailure (toList failures)
  where
    hasOtherEscape (Pragma (Escape (EscapeChar char))) = char /= '\\'
    hasOtherEscape _ = False

    runs =
      Map.fromList
        [ (lineNumber, (flags, runSourceAt lineNumber source script))
          | InstructionPos {instruction = Run (RunArgs (ArgumentsText script) flags), lineNumber} <- dockerfile
        ]

    fixFailure failure@CheckFailure {code, line} = do
      edits <- case code of
        "DL4000" -> fixMaintainer dockerfile line source
        _ -> do
          (flags, run) <- Map.lookup line runs
          fixRun code dockerfile line flags run
      guard (not (null edits))
      pure Fix {..}

-- | Fix a violation in the @RUN@ with the given flags at the given line. Finding
-- its source is slow, so that is only done if nothing else prevents the fix.
fixRun :: RuleCode -> [InstructionPos ParsedShell] -> Linenumber -> RunFlags -> Maybe RunSource -> Maybe [Edit]
fixRun code dockerfile line flags source =
  case code of
    "DL3009" -> do
      guard (canRemoveAptLists line dockerfile && not (Utils.hasCacheOrTmpfsMountWith "/var/lib/apt" flags))
      guard (not (needsCache "/var/lib/apt/lists" dockerfile))
      append "rm -rf /var/lib/apt/lists/*" =<< source
    "DL3014" -> addYes DL3014.forgotAptYesOption DL3014.installCmds
    "DL3019" -> do
      guard (not (needsCache "/var/cache/apk" dockerfile))
      run <- unlessMounted
      guard (not (needsApkIndex line dockerfile (shell run)))
      fixCommands DL3019.forgotCacheOption fixApk run
    "DL3027" -> fixApt =<< source
    "DL3030" -> addYes DL3030.forgotYumYesOption DL3030.installCmds
    "DL3032" -> cleanUp (const ["yum"]) " clean all"
    -- `-y` does the same, but `source-install` does not have it
    "DL3034" -> rename DL3034.forgotZypperYesOption "zypper -n" =<< source
    "DL3036" -> cleanUp (const ["zypper"]) " clean"
    "DL3038" -> addYes DL3038.forgotDnfYesOption DL3038.installCmds
    "DL3040" -> cleanUp DL3040.uncleaned " clean all"
    "DL3042" -> do
      guard (not (needsCache ".cache" dockerfile || any (managesPipCache . instruction) dockerfile))
      run <- unlessMounted
      traverse (fixPip run) (DL3042.cacheFillingCommands (shell run))
    "DL3046" -> rename DL3046.forgotFlagL "useradd -l" =<< source
    _ -> Nothing
  where
    append command run = pure <$> appendCommand command run
    addYes isOffending installCmds = fixCommands isOffending (insertAfter installCmds " -y") =<< source

    cleanUp programsIn arguments = do
      run <- unlessMounted
      let programs = programsIn (shell run)
      -- one that only runs under a condition may not exist in the image
      guard (all (`alwaysRunsIn` run) programs)
      append (Text.intercalate " && " (map (<> arguments) programs)) run

    -- a mounted cache is kept on purpose, and it can be anywhere, e.g. in `PIP_CACHE_DIR`
    unlessMounted = guard (not (Utils.hasCacheOrTmpfsMount flags)) *> source

-- | Whether the build would fail without files in the given cache directory,
-- because another stage copies or mounts them, or a command like @chown@ or
-- @rm@ without @-f@ is given a path in there.
needsCache :: Text -> [InstructionPos ParsedShell] -> Bool
needsCache directory = any (isNeededBy . instruction)
  where
    isNeededBy (Run (RunArgs args RunFlags {mount})) = foldArguments (Shell.anyCommands needsPath) args || any isMounted mount
    isNeededBy (Copy (CopyArgs sources _) (CopyFlags _ _ _ _ (CopySource _) _)) = any (isInCache . unSourcePath) sources
    isNeededBy _ = False
    needsPath command = not (worksWithoutPath command) && any isInCache (Shell.getArgs command)
    worksWithoutPath command@Command {name} =
      name == "mkdir" || (name == "rm" && Shell.hasAnyFlag ["f", "force"] command)
    isMounted (BindMount BindOpts {bSource = Just source, bFromImage = Just _}) = isInCache (unSourcePath source)
    isMounted (CacheMount CacheOpts {cSource = Just source, cFromImage = Just _}) = isInCache (unSourcePath source)
    isMounted _ = False
    isInCache = Text.isInfixOf directory

-- | Whether the pip cache is used on purpose, like with a directory of its own.
-- Old versions of pip, like the one of Debian 11, fail if there is nothing to
-- purge or remove.
managesPipCache :: Instruction ParsedShell -> Bool
managesPipCache (Env pairs) = any ((== "PIP_CACHE_DIR") . fst) pairs
managesPipCache (Arg name _) = name == "PIP_CACHE_DIR"
managesPipCache (Run (RunArgs args _)) = foldArguments (Shell.anyCommands needsFiles) args
  where
    needsFiles command = any (`DL3042.isCacheCommand` command) ["purge", "remove"]
managesPipCache _ = False

fixCommands :: (Command -> Bool) -> (RunSource -> Command -> Maybe Edit) -> RunSource -> Maybe [Edit]
fixCommands isOffending fix run = traverse (fix run) (filter isOffending (Shell.presentCommands (shell run)))

-- | Without network access or with its own cache, apk depends on the cache.
fixApk :: RunSource -> Command -> Maybe Edit
fixApk run command = do
  guard (not (Shell.hasAnyFlag ["no-network", "cache-dir", "cache-max-age"] command))
  insertAfter ["add"] " --no-cache" run command

fixPip :: RunSource -> Command -> Maybe Edit
fixPip run command = do
  guard (not (Shell.hasFlag "cache-dir" command))
  insertAfter ["install"] " --no-cache-dir" run command

fixApt :: RunSource -> Maybe [Edit]
fixApt run = do
  guard (all isSupported (filter isApt (Shell.presentCommands (shell run))))
  (<>)
    <$> rename isApt "apt-get" run
    <*> fixCommands isUpgrade (insertAfter ["upgrade"] " --with-new-pkgs") run
  where
    isApt Command {name} = name == "apt"
    isUpgrade command = isApt command && aptOperation command == Just "upgrade"
    isSupported = maybe False (`elem` operations) . aptOperation
    operations =
      [ "autoclean",
        "autoremove",
        "build-dep",
        "clean",
        "dist-upgrade",
        "full-upgrade",
        "install",
        "purge",
        "remove",
        "source",
        "update",
        "upgrade"
      ]

aptOperation :: Command -> Maybe Text
aptOperation = listToMaybe . Shell.dropLeadingOptions ["-o", "-c", "-t"] . Shell.getArgs

-- | Replace the name of all offending commands.
rename :: (Command -> Bool) -> Text -> RunSource -> Maybe [Edit]
rename isOffending newName run =
  sequence
    [ replaceWord run name (ShellCheck.ASTLib.getCommandTokenOrThis token) newName
      | token <- Shell.findCommandsInResult (Shell.parsed (shell run)),
        Just command@Command {name} <- [Shell.toCommand token],
        isOffending command
    ]

-- | @MAINTAINER@ takes the rest of the line as is, @LABEL@ unquotes the value
-- and expands variables in it.
fixMaintainer :: [InstructionPos args] -> Linenumber -> Text -> Maybe [Edit]
fixMaintainer dockerfile line source = do
  guard (not (any (hasMaintainerLabel . instruction) dockerfile))
  (offset, [l]) <- pure (instructionAt line source)
  let (indentation, content) = Text.span isSpace l
      (keyword, rest) = Text.splitAt (Text.length "MAINTAINER") content
      value = unquote (Text.strip rest)
      label = if Text.toLower keyword == keyword then "label" else "LABEL"
  guard (Text.toLower keyword == "maintainer")
  guard (not (Text.null value) && not ("\\" `Text.isInfixOf` value))
  pure
    [ Edit
        (offset + Text.length indentation)
        (offset + Text.length (Text.stripEnd l))
        (label <> " maintainer=\"" <> escape value <> "\"")
        False
    ]
  where
    hasMaintainerLabel (Label pairs) = any ((== "maintainer") . Text.toLower . dropQuotes . fst) pairs
    hasMaintainerLabel _ = False
    escape = Text.replace "$" "\\$" . Text.replace "\"" "\\\""
    unquote value
      | Text.any (`elem` ("\"'" :: String)) inner = value
      | otherwise = inner
      where
        inner = dropQuotes value
