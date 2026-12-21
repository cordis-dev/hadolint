module Hadolint.Formatter.JUnitSpec ( spec ) where

import Hadolint
  ( CheckFailure (..),
    DLSeverity (..),
    OutputFormat (..),
    getShortVersion,
    write,
  )
import Hadolint.Formatter.JUnit (render)
import Helpers (resultWith)
import System.IO.Silently (capture_)
import Test.Hspec
import qualified Data.ByteString as B
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Time as Time
import qualified Text.XML.Fast as XML


spec :: SpecWith ()
spec = do
  let runID = "20240102_030405"
  let runName = "Hadolint run at 2024-01-02 03:04:05"
  let providerName = Text.pack $ "Hadolint " <> getShortVersion

  let testsuites suites =
        element
          "testsuites"
          [ ("id", runID),
            ("name", runName),
            ("time", "0.001")
          ]
          [ node $
              element
                "testsuite"
                [ ("id", "hadolint"),
                  ("name", providerName),
                  ("time", "0.001"),
                  ("failures", Text.pack $ show $ length suites),
                  ("errors", "0")
                ]
                suites
          ]

  describe "Formatter: JUnit" $ do
    it "print empty results" $ do
      let checkFails = []
          expectation = testsuites []
      assertRendered checkFails expectation

    it "print one failed rule" $ do
      let checkFails =
            [ CheckFailure
                { code = "DL2001",
                  severity = DLWarningC,
                  message = "test",
                  line = 1
                }
            ]
          expectation =
            testsuites
              [ testcase "DL2001" "warning" "test" 1
              ]
      assertRendered checkFails expectation

    it "print multiple failed rules" $ do
      let checkFails =
            [ CheckFailure
                { code = "DL2001",
                  severity = DLWarningC,
                  message = "test",
                  line = 1
                },
              CheckFailure
                { code = "DL2003",
                  severity = DLInfoC,
                  message = "test 2",
                  line = 3
                }
            ]
          expectation =
            testsuites
              [ testcase "DL2001" "warning" "test" 1,
                testcase "DL2003" "info" "test 2" 3
              ]
      assertRendered checkFails expectation

    it "writes the report" $ do
      written <- capture_ (write [] [JUnit] True Nothing (NonEmpty.singleton (resultWith [])))
      fmap (XML.elementName . XML.docRoot) (XML.parse (Text.encodeUtf8 (Text.pack written))) `shouldBe` Right "testsuites"

assertRendered :: HasCallStack => [CheckFailure] -> XML.Element -> Expectation
assertRendered failures expectation =
  fmap XML.docRoot (XML.parse (render time (Just (resultWith failures)) (Just "<string>"))) `shouldBe` Right expectation
  where
    time = Time.UTCTime (Time.fromGregorian 2024 1 2) (Time.timeOfDayToTime (Time.TimeOfDay 3 4 5))

testcase :: Text.Text -> Text.Text -> Text.Text -> Int -> XML.Node
testcase code severity message line =
  node $
    element
      "testcase"
      [ ("id", "hadolint.rule." <> code),
        ("time", "0.001")
      ]
      [ node $
          element
            "failure"
            [ ("type", severity),
              ("message", message),
              ("id", code)
            ]
            [ XML.NodeText $
                Text.encodeUtf8 $
                  Text.unlines
                    [ "File: <string>",
                      "Line: " <> Text.pack (show line),
                      "Category: Hadolint - Dockerfile Static Analysis",
                      severity <> ": " <> message
                    ]
            ]
      ]

element :: B.ByteString -> [(B.ByteString, Text.Text)] -> [XML.Node] -> XML.Element
element name attrs =
  XML.Element name [XML.Attribute k (Text.encodeUtf8 v) | (k, v) <- attrs]

node :: XML.Element -> XML.Node
node = XML.NodeElement
