module Hadolint.Rule.DL3045 (rule) where

import qualified Data.Char as Char
import qualified Data.Text as Text
import Hadolint.Rule
import qualified Hadolint.Utils as Utils
import Language.Docker.Syntax

rule :: Rule args
rule = customRule check (emptyState Utils.noStages)
  where
    code = "DL3045"
    severity = DLWarningC
    message = "`COPY` to a relative destination without `WORKDIR` set."

    check _ st (From from) = st |> modify (Utils.enterStage from)
    check _ st (Workdir _) = st |> modify Utils.flagStage
    check line st (Copy (CopyArgs _ (TargetPath dest)) _)
      | Utils.isStageFlagged (state st) = st -- workdir has been set
      | "/" `Text.isPrefixOf` dropQuotes dest = st -- absolute dest. normal
      | isWindowsAbsolute (dropQuotes dest) = st -- absolute dest. windows
      | "$" `Text.isPrefixOf` dropQuotes dest = st -- dest is a variable
      | otherwise = st |> addFail CheckFailure {..}
    check _ st _ = st
{-# INLINEABLE rule #-}

isWindowsAbsolute :: Text.Text -> Bool
isWindowsAbsolute path
  | Just (d, r1) <- Text.uncons path,
    Just (c, _) <- Text.uncons r1,
    Char.isLetter d && ':' == c = True
  | otherwise = False
