module Hadolint.Rule.DL3042 (cacheFillingCommands, isCacheCommand, rule) where

import Control.Applicative ((<|>))
import Data.List (isInfixOf)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Hadolint.Rule
import qualified Hadolint.Shell as Shell
import qualified Hadolint.Utils as Utils
import Language.Docker.Syntax

data Acc = Acc
  { stages :: Utils.StageFlags,
    -- | Whether a global @ARG@, one before the first @FROM@, disables the cache.
    -- @Nothing@ until that @FROM@.
    globalNoCache :: Maybe Bool
  }

rule :: Rule Shell.ParsedShell
rule = dl3042 <> onbuild dl3042
{-# INLINEABLE rule #-}

dl3042 :: Rule Shell.ParsedShell
dl3042 = customRule check (emptyState (Acc Utils.noStages Nothing))
  where
    code = "DL3042"
    severity = DLWarningC
    message = "Avoid use of cache directory with pip.\
              \ Use `pip install --no-cache-dir <package>`"
    check _ st (From from) = st |> modify (enterStage from)
    check _ st (Env pairs) = st |> modify (registerEnv pairs)
    check _ st (Arg name (Just value)) = st |> modify (registerEnv [(name, value)])
    check _ st (Arg "PIP_NO_CACHE_DIR" Nothing) = st |> modify redeclareGlobalArg
    check line st (Run (RunArgs args flags)) =
      checkRun line st args flags
        |> if foldArguments (Shell.anyCommands configuresNoCache) args then modify flagStage else id
    check _ st _ = st

    checkRun line st args flags
      | Utils.isStageFlagged (stages (state st)) = st
      | foldArguments (null . cacheFillingCommands) args = st
      | Utils.hasCacheOrTmpfsMountWith ".cache/pip" flags = st
      | Utils.hasCacheOrTmpfsMountAt "/.cache" flags = st
      | otherwise = st |> addFail CheckFailure {..}
{-# INLINEABLE dl3042 #-}

-- | Every @pip install@ that no earlier command configures without a cache and no later command clears.
cacheFillingCommands :: Shell.ParsedShell -> [Shell.Command]
cacheFillingCommands =
  map fst
    . filter fillsCache
    . takeWhile (not . clearsCache . fst)
    . reverse
    . takeWhile (not . configuresNoCache . fst)
    . Shell.commandsWithVariables
  where
    fillsCache (cmd, variables) = forgotNoCacheDir cmd && not (setsNoCache variables)

-- | @pip config set@, or a command such as @echo@ writing a pip config file, that sets no-cache-dir.
-- A @--no-cache-dir@ flag only applies to the command given it.
configuresNoCache :: Shell.Command -> Bool
configuresNoCache cmd@(Shell.Command name _ _)
  | isPip = all (`elem` args) ["config", "set"] && any mentionsNoCacheDir args
  | otherwise = any mentionsNoCacheDir (filter (not . Text.isPrefixOf "-") args)
  where
    args = Shell.getArgs cmd
    isPip =
      "pip" `Text.isPrefixOf` name
        || ("python" `Text.isPrefixOf` name && ["-m", "pip"] `isInfixOf` args)
    mentionsNoCacheDir = Text.isInfixOf "no-cache-dir" . Text.toLower

clearsCache :: Shell.Command -> Bool
clearsCache cmd =
  isCacheCommand "purge" cmd || Shell.isRecursiveRemoval cacheDirs cmd
  where
    cacheDirs =
      [ home <> dir <> end
        | home <- ["/root", "~", "$HOME", "${HOME}"],
          dir <- ["/.cache", "/.cache/pip"],
          end <- ["", "/", "/*"]
      ]

-- | Whether the command is @pip cache@ with the given operation.
isCacheCommand :: Text -> Shell.Command -> Bool
isCacheCommand operation cmd@(Shell.Command name _ _) =
  ("pip" `Text.isPrefixOf` name || "python" `Text.isPrefixOf` name)
    && ["cache", operation] `isInfixOf` Shell.getArgs cmd

forgotNoCacheDir :: Shell.Command -> Bool
forgotNoCacheDir cmd =  Shell.isPipInstall cmd
    && not (usesNoCacheDir cmd)
    && not (isPipWrapper cmd)

-- | pip accepts any unambiguous abbreviation of its options.
usesNoCacheDir :: Shell.Command -> Bool
usesNoCacheDir cmd = any isNoCacheDir (Shell.getArgs cmd)
  where
    isNoCacheDir arg =
      "--no-ca" `Text.isPrefixOf` arg && arg `Text.isPrefixOf` "--no-cache-dir"

isPipWrapper :: Shell.Command -> Bool
isPipWrapper cmd@(Shell.Command name _ _) = isWrapper "pipx" || isWrapper "pipenv"
  where
    isWrapper :: Text.Text -> Bool
    isWrapper w =
      w `Text.isInfixOf` name
        || ("python" `Text.isPrefixOf` name && ["-m", w] `isInfixOf` Shell.getArgs cmd)

enterStage :: BaseImage -> Acc -> Acc
enterStage from Acc {stages, globalNoCache} =
  Acc
    { stages = Utils.enterStage from stages,
      globalNoCache = globalNoCache <|> Just (Utils.isStageFlagged stages)
    }

registerEnv :: Pairs -> Acc -> Acc
registerEnv pairs acc
  | setsNoCache pairs = flagStage acc
  | otherwise = acc

-- | An @ARG@ without a value takes the one of the global @ARG@.
redeclareGlobalArg :: Acc -> Acc
redeclareGlobalArg acc
  | globalNoCache acc == Just True = flagStage acc
  | otherwise = acc

flagStage :: Acc -> Acc
flagStage acc = acc {stages = Utils.flagStage (stages acc)}

setsNoCache :: Pairs -> Bool
setsNoCache = any disablesCache . lookup "PIP_NO_CACHE_DIR"

-- | pip disables its cache whenever @PIP_NO_CACHE_DIR@ holds a valid boolean,
-- even a false one like @off@ or @0@. It does so on purpose, to stay backwards
-- compatible.
disablesCache :: Text -> Bool
disablesCache value = Text.toLower (dropQuotes value) `Set.member` booleans
  where
    booleans =
      Set.fromList
        ["1", "true", "t", "yes", "y", "on", "0", "false", "f", "no", "n", "off"]
