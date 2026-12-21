module Hadolint.Formatter.JUnit ( hWrite, render ) where


import qualified Data.ByteString as B
import Data.Foldable
import Data.Maybe
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Time as Time
import Hadolint.Formatter.Format
  ( Result (..),
    errorBundlePretty,
    errorPosition,
    severityText,
  )
import Hadolint.Rule (CheckFailure (..), RuleCode (..))
import Hadolint.Meta (getShortVersion)
import System.IO (Handle)
import Text.Megaparsec (TraversableStream)
import Text.Megaparsec.Error
  ( ParseErrorBundle,
    ShowErrorComponent,
  )
import Text.Megaparsec.Pos (sourceColumn, sourceLine, unPos)
import Text.Megaparsec.Stream (VisualStream)
import qualified Text.XML.Fast as XML


providerName :: Text.Text
providerName = "Hadolint " <> Text.pack getShortVersion

providerID :: Text.Text
providerID = "hadolint"


hWrite ::
  (Foldable f, VisualStream s, TraversableStream s, ShowErrorComponent e) =>
  Handle -> f (Result s e) -> Maybe FilePath -> IO ()
hWrite handle results maybeFilepath = do
  time <- Time.getCurrentTime
  B.hPutStr handle $ render time results maybeFilepath

render ::
  (Foldable f, VisualStream s, TraversableStream s, ShowErrorComponent e) =>
  Time.UTCTime -> f (Result s e) -> Maybe FilePath -> B.ByteString
render time results maybeFilepath = XML.render document
  where
    document :: XML.Document
    document =
      XML.Document
        { docProlog = XML.Prolog (Just xmlDecl) [] Nothing [],
          docRoot = root,
          docEpilog = []
        }

    xmlDecl = XML.XmlDecl "1.0" (Just "UTF-8") Nothing

    root :: XML.Element
    root =
      element
        "testsuites"
        [ ("id", runID),
          ("name", runName),
          ("time", "0.001")
        ]
        (fmap ( `renderResult` maybeFilepath ) ( toList results ))

    runID :: Text.Text
    runID =
      Text.pack $ Time.formatTime Time.defaultTimeLocale "%Y%m%d_%H%M%S" time

    runName :: Text.Text
    runName =
      Text.pack $ Time.formatTime Time.defaultTimeLocale "Hadolint run at %Y-%m-%d %H:%M:%S" time

renderResult ::
  (VisualStream s, TraversableStream s, ShowErrorComponent e) =>
  Result s e -> Maybe FilePath -> XML.Node
renderResult Result {fileName = filename, errors, checks} maybeFilepath =
  XML.NodeElement $
    element
      "testsuite"
      [ ("id", providerID),
        ("name", providerName),
        ("time", "0.001"),
        ("failures", Text.pack $ show $ length findings),
        ("errors", Text.pack $ show parseErrors)
      ]
      findings
  where
    findings = toList ( errorNodes <> checkNodes )
    parseErrors = length errorNodes
    errorNodes = fmap ( `errorToNode` file ) errors
    checkNodes = fmap ( `checkToNode` file ) checks
    file = if null maybeFilepath then filename else Text.pack $ fromMaybe "" maybeFilepath

errorToNode ::
  (VisualStream s, TraversableStream s, ShowErrorComponent e) =>
  ParseErrorBundle s e -> Text.Text -> XML.Node
errorToNode err filename =
  XML.NodeElement $
    element
      "testcase"
      [ ("id", providerID <> ".error"),
        ("name", "DL1000"),
        ("time", "0.001")
      ]
      [ XML.NodeElement $
          element
            "failure"
            [ ("type", "error"),
              ("message", "parse error at line " <> line <> ", column " <> column)
            ]
            [ textNode $
                Text.unlines
                  [ "Parse Error in " <> filename,
                    "Line: " <> line,
                    "Column: " <> column,
                    "Parse Error: " <> Text.pack ( errorBundlePretty err )
                  ]
            ]
      ]
  where
    line = Text.pack ( show $ unPos $ sourceLine $ errorPosition err )
    column = Text.pack ( show $ unPos $ sourceColumn $ errorPosition err )

checkToNode :: CheckFailure -> Text.Text -> XML.Node
checkToNode CheckFailure {..} filename =
  XML.NodeElement $
    element
      "testcase"
      [ ("id", providerID <> ".rule." <> unRuleCode code),
        ("time", "0.001")
      ]
      [ XML.NodeElement $
          element
            "failure"
            [ ("type", severityText severity),
              ("message", message),
              ("id", unRuleCode code)
            ]
            [ textNode $
                Text.unlines
                  [ "File: " <> filename,
                    "Line: " <> Text.pack ( show line ),
                    "Category: Hadolint - Dockerfile Static Analysis",
                    severityText severity <> ": " <> message
                  ]
            ]
      ]

element :: B.ByteString -> [(B.ByteString, Text.Text)] -> [XML.Node] -> XML.Element
element name attrs =
  XML.Element name [XML.Attribute k (Text.encodeUtf8 v) | (k, v) <- attrs]

textNode :: Text.Text -> XML.Node
textNode = XML.NodeText . Text.encodeUtf8
