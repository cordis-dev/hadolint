module Hadolint.Lint
  ( lintIO,
    lint,
    analyze,
    TrustedRegistry,
  )
where

import Control.Monad (unless)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Hadolint.Config.Configuration (Configuration (..))
import Hadolint.Fix (Fix (..), applyFixes, findFixes)
import Hadolint.Rule (RuleCode, DLSeverity (..), CheckFailure (..), Failures, foldArguments)
import Hadolint.Shell (ParsedShell, parseShell)
import Language.Docker.Parser (DockerfileError, Error)
import Language.Docker.Syntax (Dockerfile, Instruction (Run), InstructionPos (..), RunArgs (..))
import System.Directory (getFileSize)
import qualified Control.Parallel.Strategies as Parallel
import qualified Data.ByteString as ByteString
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map as Map
import qualified Data.Sequence as Seq
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import qualified Hadolint.Formatter.Format as Format
import qualified Hadolint.Process
import qualified Hadolint.Shell as Shell
import qualified Language.Docker as Docker


type TrustedRegistry = Text


-- | Performs the process of parsing the dockerfile and analyzing it with all
-- the applicable rules, depending on the list of ignored rules. Violations of
-- the given rules, or of every rule for @all@, are fixed in the files first, as
-- far as possible. Without any such rule, the results only tell what is fixable
-- if a format shows it.
lintIO ::
  Configuration ->
  [RuleCode] ->
  NonEmpty.NonEmpty FilePath ->
  IO (NonEmpty.NonEmpty (Format.Result Text DockerfileError))
lintIO config fixRules paths = do
  loaded <- mapM load paths
  let files = inParallel Parallel.rseq $ fixFile config fixRules <$> loaded
  sequence_ (NonEmpty.zipWith writeFixed loaded files)
  return . inParallel evaluate $ toResult <$> files
  where
    load = loadFile config (not (null fixRules) || showsFixable)
    showsFixable = any Format.showsFixable (formats config)

    writeFixed original fixed =
      unless (source fixed == source original) $
        mapM_ (ByteString.writeFile (path fixed) . Encoding.encodeUtf8) (source fixed)

    inParallel strategy = Parallel.withStrategy (Parallel.parTraversable strategy)
    evaluate result
      | showsFixable = result <$ Parallel.rseq (Format.fixable result)
      | otherwise = Parallel.rseq result

data SourceFile = SourceFile
  { path :: FilePath,
    -- | The exact text of the file, if it is needed. There is none for the
    -- standard input, or if the file could not be written back the same way.
    source :: Maybe Text,
    -- | This is lazy to parse and analyze the files in parallel.
    analyzed :: ~(Either Error (ParsedDockerfile, Failures))
  }

-- | Parsing the scripts is slow, so they are kept for finding the fixes.
type ParsedDockerfile = [InstructionPos ParsedShell]

loadFile :: Configuration -> Bool -> FilePath -> IO SourceFile
loadFile config _ "-" = SourceFile "-" Nothing . withFailures config parseShell <$> Docker.parseStdin
loadFile config needsSource path = do
  analyzed <- withFailures config parseShell <$> Docker.parseFile path
  -- a pipe can be read only once, its size is 0
  isReadable <- if needsSource then (> 0) <$> getFileSize path else return False
  source <-
    if isReadable
      then either (const Nothing) Just . Encoding.decodeUtf8' <$> ByteString.readFile path
      else return Nothing
  return SourceFile {..}

withFailures :: Configuration -> (Text -> ParsedShell) -> Either Error Dockerfile -> Either Error (ParsedDockerfile, Failures)
withFailures config parseScript = fmap (analyzeParsed . map (fmap parseScript))
  where
    analyzeParsed dockerfile =
      (dockerfile, fixSeverity config (Hadolint.Process.runParsed config dockerfile))

-- | Like 'parseShell', but take the scripts that did not change from the given
-- Dockerfile.
reparseShell :: ParsedDockerfile -> Text -> ParsedShell
reparseShell dockerfile = \script -> fromMaybe (parseShell script) (Map.lookup script known)
  where
    known =
      Map.fromList
        [ (foldArguments Shell.original args, foldArguments id args)
          | InstructionPos {instruction = Run (RunArgs args _)} <- dockerfile
        ]

-- | Fix the violations of the given rules, as far as possible. A fix can reveal
-- a violation of another rule or allow a fix in an earlier instruction, so there
-- are several passes, but never an endless number. A pass is dropped if the file
-- could not be parsed after it.
fixFile :: Configuration -> [RuleCode] -> SourceFile -> SourceFile
fixFile config fixRules = go (10 :: Int)
  where
    fixesAll = "all" `elem` fixRules
    go passes file
      | passes > 0,
        SourceFile {source = Just source, analyzed = Right (dockerfile, _)} <- file,
        fixes@(_ : _) <- findFixes source dockerfile (wantedFailures dockerfile),
        fixed <- applyFixes fixes source,
        analyzed@(Right _) <- withFailures config (reparseShell dockerfile) (Docker.parseText (withoutByteOrderMark fixed)) =
          go (passes - 1) file {source = Just fixed, analyzed}
      | otherwise = file
    -- unlike `parseFile`, `parseText` does not skip it
    withoutByteOrderMark text = fromMaybe text (Text.stripPrefix "\xFEFF" text)
    -- nothing that ShellCheck finds can be fixed
    wantedFailures = Seq.filter isWanted . fixSeverity config . Hadolint.Process.runWithoutShellcheck config
    isWanted CheckFailure {code} = fixesAll || code `elem` fixRules

toResult :: SourceFile -> Format.Result Text DockerfileError
toResult SourceFile {..} =
  case (source, analyzed) of
    (Just text, Right (dockerfile, _)) ->
      result {Format.fixable = Seq.fromList (map failure (findFixes text dockerfile (Format.checks result)))}
    _ -> result
  where
    result = Format.toResult (Text.pack path) (snd <$> analyzed)

lint ::
  Configuration ->
  [(Text, Either Error Dockerfile)] ->
  [Format.Result Text DockerfileError]
lint config parsedFiles = gather results `Parallel.using` parallelRun
  where
    gather = fmap (uncurry Format.toResult)
    results =
      [ ( name,
          fmap (analyze config) parseResult
        )
        | (name, parseResult) <- parsedFiles
      ]
    parallelRun = Parallel.parList Parallel.rseq

analyze :: Configuration -> Dockerfile -> Failures
analyze config dockerfile = fixer process
  where
    fixer = fixSeverity config
    process = Hadolint.Process.run config dockerfile

fixSeverity ::
  Configuration ->
  Failures ->
  Failures
fixSeverity Configuration {..} =
  Seq.filter ignoredRules . Seq.mapWithIndex (const correctSeverity)
  where
    correctSeverity =
      makeSeverity DLErrorC errorRules
        . makeSeverity DLWarningC warningRules
        . makeSeverity DLInfoC infoRules
        . makeSeverity DLStyleC styleRules

    ignoredRules = ignoreFilter ignoreRules

    makeSeverity s rules rule@CheckFailure {code} =
      if code `elem` rules
        then rule {severity = s}
        else rule

    ignoreFilter :: [RuleCode] -> CheckFailure -> Bool
    ignoreFilter ignored CheckFailure {code, severity} =
      code `notElem` ignored && severity /= DLIgnoreC
