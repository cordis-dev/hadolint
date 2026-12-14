module Hadolint.Fix.RunSource
  ( Edit (..),
    RunSource,
    alwaysRunsIn,
    appendCommand,
    applyEdits,
    insertAfter,
    instructionAt,
    replaceWord,
    runSourceAt,
    shell,
  )
where

import Control.Monad (guard)
import Data.Char (isSpace)
import Data.List (find, sortOn)
import qualified Data.Map as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Hadolint.Shell (CmdPart (..), Command (..), ParsedShell (..))
import qualified Hadolint.Shell as Shell
import Language.Docker.Syntax (Linenumber)
import ShellCheck.AST
  ( Id (..),
    Token,
    getId,
    pattern T_AndIf,
    pattern T_Annotation,
    pattern T_Banged,
    pattern T_BraceGroup,
    pattern T_Condition,
    pattern T_ForIn,
    pattern T_Function,
    pattern T_OrIf,
    pattern T_Pipeline,
    pattern T_Redirecting,
    pattern T_Script,
    pattern T_SimpleCommand,
    pattern T_Subshell,
  )
import qualified ShellCheck.ASTLib
import ShellCheck.Interface

-- | Replaces the characters from @start@ up to @end@ of a file.
data Edit = Edit
  { start :: Int,
    end :: Int,
    replacement :: Text,
    -- | Whether it adds a command, which has to stay behind the options that
    -- other edits add at the same place.
    addsCommand :: Bool
  }

-- | The shell part of a @RUN@ as it is written in the file. @shell@ is parsed
-- from a copy in which everything that is no shell code is blanked out, so that
-- its positions are those in @written@.
data RunSource = RunSource
  { offset :: Int,
    written :: Text,
    shell :: ParsedShell
  }

-- | Apply edits that do not overlap.
applyEdits :: [Edit] -> Text -> Text
applyEdits edits source = foldr apply source (sortOn (\Edit {..} -> (start, addsCommand)) edits)
  where
    -- the last one goes first, so the positions of the others stay valid
    apply Edit {..} text = Text.take start text <> replacement <> Text.drop end text

-- | The lines of the instruction that starts at the given line, with their line
-- endings, and the offset of the first one. That includes the comments and
-- empty lines within the instruction.
instructionAt :: Linenumber -> Text -> (Int, [Text])
instructionAt line source = (sum (map Text.length before), continue rest)
  where
    (before, rest) = splitAt (line - 1) (linesWithEndings source)

    continue [] = []
    continue (l : ls)
      | isContinued l = l : skipped ++ continue remaining
      | otherwise = [l]
      where
        (skipped, remaining) = span isSkipped ls

    isContinued = Text.isSuffixOf "\\" . Text.stripEnd

-- | Whether a line is empty or a comment.
isSkipped :: Text -> Bool
isSkipped l = Text.null (Text.strip l) || "#" `Text.isPrefixOf` Text.stripStart l

linesWithEndings :: Text -> [Text]
linesWithEndings text
  | Text.null text = []
  | otherwise = (l <> Text.take 1 rest) : linesWithEndings (Text.drop 1 rest)
  where
    (l, rest) = Text.breakOn "\n" text

-- | Find the @RUN@ at the given line. There is none if its source can't be
-- matched to the parsed instruction.
runSourceAt :: Linenumber -> Text -> ParsedShell -> Maybe RunSource
runSourceAt line source expected
  | Text.toLower (Text.take 3 keywordOnwards) /= "run" = Nothing
  | "<<" `Text.isInfixOf` code = Nothing -- heredocs
  | commandsIn shell /= commandsIn expected = Nothing
  | otherwise = Just RunSource {..}
  where
    (instructionOffset, ls) = instructionAt line source
    blanked = Text.concat (map blank ls)
    keywordOnwards = Text.stripStart blanked
    code = dropFlags (Text.stripStart (Text.drop 3 keywordOnwards))
    skippedLength = Text.length blanked - Text.length code
    offset = instructionOffset + skippedLength
    written = Text.drop skippedLength (Text.concat ls)
    -- parsing is slow, and there is nothing to blank out in most one-liners
    shell
      | Text.stripEnd code == Text.stripEnd (original expected) = expected
      | otherwise = Shell.parseShell code

    dropFlags t
      | "--" `Text.isPrefixOf` t = dropFlags (Text.stripStart (Text.dropWhile (/= ' ') t))
      | otherwise = t

    commandsIn parsedShell =
      [ (name, map (Text.filter (not . isSpace)) (Shell.getArgs command))
        | command@Command {name} <- presentCommands parsedShell
      ]

-- | Replace everything that is no shell code with as many spaces.
blank :: Text -> Text
blank l
  | isSkipped l = Text.replicate (Text.length l) " "
  | otherwise = Text.justifyLeft (Text.length l) ' ' (Text.map spaceOut content)
  where
    stripped = Text.stripEnd l
    content = fromMaybe stripped (Text.stripSuffix "\\" stripped)
    spaceOut c = if isSpace c then ' ' else c

-- | The line ending used by the first line of a text.
lineEnding :: Text -> Text
lineEnding text
  | "\r" `Text.isSuffixOf` fst (Text.breakOn "\n" text) = "\r\n"
  | otherwise = "\n"

-- | Where a word of the script is in the file, unless it is not written as is,
-- e.g. because it is quoted.
locate :: RunSource -> Text -> Id -> Maybe (Int, Int)
locate RunSource {..} word tokenId = do
  (begins, ends) <- Map.lookup tokenId (prTokenPositions (parsed shell))
  let from = column begins
      to = column ends
  guard (Text.take (to - from) (Text.drop from written) == word)
  pure (offset + from, offset + to)
  where
    -- the script is a single line, as the line breaks are blanked out
    column position = fromIntegral (posColumn position) - 1

-- | Insert text after the first of the given arguments.
insertAfter :: [Text] -> Text -> RunSource -> Command -> Maybe Edit
insertAfter wanted text run command = do
  CmdPart {..} <- find ((`elem` wanted) . arg) (arguments command)
  (_, position) <- locate run arg (Id partId)
  pure (Edit position position text False)

replaceWord :: RunSource -> Text -> Token -> Text -> Maybe Edit
replaceWord run word token text = do
  (from, to) <- locate run word (getId token)
  pure (Edit from to text False)

-- | Run another command after all others succeeded.
appendCommand :: Text -> RunSource -> Maybe Edit
appendCommand command RunSource {..} = do
  guard (any endsSimply (prRoot (parsed shell)))
  let code = Text.stripEnd (original shell)
      position = offset + Text.length code
      extended = Shell.parseShell (code <> " && " <> command)
  -- there is no other command if it ends up in a comment or after a separator
  guard (length (presentCommands extended) > length (presentCommands shell))
  pure (Edit position position (separator (Text.take (Text.length code) written) <> command) True)
  where
    -- `set -e` is ignored within everything on the left of `&&`, so a loop, a
    -- group or a function would go on after a failure
    endsSimply (T_Script _ _ commands) = any endsSimply (take 1 (reverse commands))
    endsSimply (T_Annotation _ _ token) = endsSimply token
    endsSimply (T_AndIf _ _ token) = endsSimply token
    endsSimply (T_OrIf _ _ token) = endsSimply token
    endsSimply (T_Banged _ token) = endsSimply token
    endsSimply (T_Pipeline _ _ commands) = all endsSimply commands
    endsSimply (T_Redirecting _ _ token) = endsSimply token
    endsSimply T_Condition {} = True
    endsSimply (T_SimpleCommand _ _ cmdWords) =
      not (any isUnsuitable (ShellCheck.ASTLib.getLiteralString =<< listToMaybe cmdWords))
        && null (Shell.extractTokensWith functionName (parsed shell))
    endsSimply _ = False

    -- nothing runs after the first two, and `set -e` would be ignored within a
    -- sourced script, too
    isUnsuitable = (`elem` ["exit", "exec", ".", "source", "eval"])

    functionName (T_Function _ _ _ name _) = Just name
    functionName _ = Nothing

-- | Whether the program runs every time that a command appended to the script
-- does, and not just as a fallback or under a condition.
alwaysRunsIn :: Text -> RunSource -> Bool
alwaysRunsIn program RunSource {shell} = any (certain True) (prRoot (parsed shell))
  where
    -- the flag tells whether a failure prevents the appended command
    certain failureStops (T_Script _ _ commands) = certainInList failureStops commands
    certain failureStops (T_Annotation _ _ token) = certain failureStops token
    certain failureStops (T_BraceGroup _ commands) = certainInList failureStops commands
    certain failureStops (T_Subshell _ commands) = certainInList failureStops commands
    certain failureStops (T_AndIf _ left right) =
      certain failureStops left || (failureStops && certain True right)
    -- a fallback can make up for a missing program, like another package manager
    certain failureStops (T_OrIf _ left right) =
      certain False left && (certain failureStops right || all isHarmless (commandsIn right))
    certain _ (T_Banged _ token) = certain False token
    certain failureStops (T_Pipeline _ _ [command]) = certain failureStops command
    certain _ (T_Pipeline _ _ commands) = any (certain False) commands
    certain failureStops (T_Redirecting _ _ token) = certain failureStops token
    certain _ (T_ForIn _ _ _ commands) = any (certain False) commands
    certain _ token@T_SimpleCommand {} = (name <$> Shell.toCommand token) == Just program
    certain _ _ = False

    certainInList failureStops commands =
      any (certain False) (drop 1 reversed) || any (certain failureStops) (take 1 reversed)
      where
        reversed = reverse commands

    commandsIn token = Shell.findCommandsInResult (parsed shell) {prRoot = Just token}
    isHarmless = maybe False ((`elem` ["true", ":", "echo", "exit", "false"]) . name) . Shell.toCommand

-- | What to put between the last command and another one, in the style of the
-- script.
separator :: Text -> Text
separator script =
  case drop 1 codeLines of
    [] -> " && "
    continuations
      | l : _ <- filter (Text.isPrefixOf "&&" . Text.stripStart) (reverse continuations) ->
          lineBreak <> Text.takeWhile (`elem` ("& \t" :: String)) l
      | (_, l) : _ <- filter (endsWithAnd . fst) (reverse (zip codeLines continuations)) ->
          " &&" <> lineBreak <> indentation l
      | otherwise -> lineBreak <> indentation (last continuations) <> "&& "
  where
    codeLines = filter (not . isSkipped) (Text.lines script)
    indentation = Text.takeWhile isSpace
    lineBreak = " \\" <> lineEnding script
    endsWithAnd = Text.isSuffixOf "&&" . Text.stripEnd . Text.dropWhileEnd (== '\\') . Text.stripEnd
