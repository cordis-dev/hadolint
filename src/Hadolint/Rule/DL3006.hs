module Hadolint.Rule.DL3006 (rule) where

import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Hadolint.Rule
import Hadolint.Utils qualified as Utils
import Language.Docker.Syntax

rule :: Rule args
rule = customRule check (emptyState Set.empty)
  where
    code = "DL3006"
    severity = DLWarningC
    message = "Always tag the version of an image explicitly"

    check line st (From from) =
      let newState = st |> modify (insertFromAlias from)
       in case from of
            BaseImage {image = (Image _ "scratch")} -> newState
            BaseImage {digest = Just _} -> newState
            BaseImage {tag = Nothing} ->
              -- When the image being used is a previously defined FROM alias,
              -- then we can safely ignore that the image is not tagged. Otherwise
              -- we marked it as a failure
              if isPreviousStage from (state st)
                then newState
                else newState |> addFail (CheckFailure {..})
            _ -> newState
    check _ st _ = st
{-# INLINEABLE rule #-}

-- | Whether the @FROM@ refers to a previously defined stage. An image that
-- starts with a variable can't be resolved, so it is assumed to be one.
isPreviousStage :: BaseImage -> Set.Set Text -> Bool
isPreviousStage from aliases =
  "$" `Text.isPrefixOf` dropQuotes (imageName (image from))
    || any (Utils.refersToStage from) aliases

insertFromAlias :: BaseImage -> Set.Set Text -> Set.Set Text
insertFromAlias BaseImage {alias = Just a} st = st |> Set.insert (unImageAlias a)
insertFromAlias _ st = st
