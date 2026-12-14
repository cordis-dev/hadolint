module Hadolint.Utils
  ( StageFlags,
    enterStage,
    flagStage,
    hasCacheOrTmpfsMount,
    hasCacheOrTmpfsMountAt,
    hasCacheOrTmpfsMountWith,
    isStageFlagged,
    noStages,
    refersToStage
  )
where

import Data.Char (isAlphaNum)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Set as Set
import Hadolint.Rule (dropQuotes)
import Language.Docker.Syntax


-- Returns true if the given RunFlags contain a mount of type cache or tmpfs at
-- a location that contains the path fragment `frag`.
hasCacheOrTmpfsMountWith :: Text.Text -> RunFlags -> Bool
hasCacheOrTmpfsMountWith frag = hasCacheOrTmpfsMountWhere (frag `Text.isInfixOf`)

-- Returns true if the given RunFlags contain a mount of type cache or tmpfs at
-- a directory whose path ends in `dir`.
hasCacheOrTmpfsMountAt :: Text.Text -> RunFlags -> Bool
hasCacheOrTmpfsMountAt dir =
  hasCacheOrTmpfsMountWhere ((dir `Text.isSuffixOf`) . Text.dropWhileEnd (== '/'))

hasCacheOrTmpfsMountWhere :: (Text.Text -> Bool) -> RunFlags -> Bool
hasCacheOrTmpfsMountWhere matches RunFlags { mount } =
  any isMatch mount
  where
    isMatch (CacheMount CacheOpts {cTarget = TargetPath {unTargetPath = t}}) = matches t
    isMatch (TmpfsMount TmpOpts {tTarget = TargetPath {unTargetPath = t}}) = matches t
    isMatch _ = False

-- Returns true if the given RunFlags contain a mount of type cache or tmpfs
hasCacheOrTmpfsMount :: RunFlags -> Bool
hasCacheOrTmpfsMount = hasCacheOrTmpfsMountWhere (const True)

-- | A yes/no property of the build stages, kept as the set of stages that have
-- it. Stages go by their alias. @Nothing@ is the current stage if it has no
-- alias, or if there was no @FROM@ yet, e.g. within an @ONBUILD@ context. No
-- later stage can be based on it.
data StageFlags = StageFlags
  { currentStage :: Maybe Text,
    flaggedStages :: Set.Set (Maybe Text)
  }

noStages :: StageFlags
noStages = StageFlags {currentStage = Nothing, flaggedStages = Set.empty}

-- | Start the stage of a @FROM@. It inherits the flag of the stage it is based
-- on, if any.
enterStage :: BaseImage -> StageFlags -> StageFlags
enterStage from StageFlags {flaggedStages} =
  StageFlags {currentStage = stage, flaggedStages = update stage flaggedStages}
  where
    stage = unImageAlias <$> alias from
    -- an earlier stage may have had the same alias, or none either
    update = if inherited then Set.insert else Set.delete
    inherited = any (any (refersToStage from)) flaggedStages

-- | Set the flag of the current stage.
flagStage :: StageFlags -> StageFlags
flagStage StageFlags {currentStage, flaggedStages} =
  StageFlags {currentStage, flaggedStages = Set.insert currentStage flaggedStages}

-- | Whether the flag of the current stage is set.
isStageFlagged :: StageFlags -> Bool
isStageFlagged StageFlags {currentStage, flaggedStages} =
  currentStage `Set.member` flaggedStages

-- | Whether a @FROM@ refers to the given stage alias. It never does if it has a
-- registry, tag or digest, as Docker compares the whole reference. Docker
-- ignores the case of stage names. Variables inside the name (e.g.
-- @base-${TARGETARCH}@) are treated as wildcards, but a name that starts with
-- a variable could be any image and refers to no stage in particular.
refersToStage :: BaseImage -> Text -> Bool
refersToStage BaseImage {image = Image Nothing quotedName, tag = Nothing, digest = Nothing} stage
  | "$" `Text.isPrefixOf` name = False
  | otherwise = matchesLiterals (literalParts (Text.toLower name)) (Text.toLower stage)
  where
    name = dropQuotes quotedName
refersToStage _ _ = False

-- | The literal parts of a name around its variables, e.g.
-- @base-${ARCH}-slim@ gives @["base-", "-slim"]@.
literalParts :: Text -> [Text]
literalParts t =
  case Text.breakOn "$" t of
    (lit, rest)
      | Text.null rest -> [lit]
      | otherwise -> lit : literalParts (dropVariable (Text.drop 1 rest))
  where
    dropVariable r
      | Just inner <- Text.stripPrefix "{" r = dropBraces 1 inner
      | otherwise = Text.dropWhile (\c -> isAlphaNum c || c == '_') r

    -- defaults can hold further variables, e.g. @${A:-${B}}@
    dropBraces :: Int -> Text -> Text
    dropBraces 0 r = r
    dropBraces depth r =
      case Text.uncons (Text.dropWhile (`notElem` ['{', '}']) r) of
        Nothing -> ""
        Just ('{', rest) -> dropBraces (depth + 1) rest
        Just (_, rest) -> dropBraces (depth - 1) rest

-- | Whether the text consists of the literals in order, with anything in
-- between them.
matchesLiterals :: [Text] -> Text -> Bool
matchesLiterals [] t = Text.null t
matchesLiterals (first : rest) t =
  maybe False (go rest) (Text.stripPrefix first t)
  where
    go [] r = Text.null r
    go [lastLit] r = lastLit `Text.isSuffixOf` r
    go ("" : lits) r = go lits r -- between adjacent variables, `breakOn` rejects it
    go (lit : lits) r =
      case Text.breakOn lit r of
        (_, match)
          | Text.null match -> False
          | otherwise -> go lits (Text.drop (Text.length lit) match)
