module Hadolint.Formatter.JsonSpec (spec) where

import Data.Aeson hiding (Result)
import Hadolint
import Hadolint.Formatter.Json (render)
import Helpers (resultWith)
import Test.Hspec

spec :: SpecWith ()
spec =
  describe "Formatter: JSON" $
    it "marks only the checks that can be fixed" $ do
      let check line = CheckFailure {code = "DL3042", severity = DLInfoC, message = "test", line}
          result = (resultWith [check 1, check 2]) {fixable = [check 2]}
          expected line = ["file" .= String "<string>", "line" .= Number line, "column" .= Number 1, "level" .= String "info", "code" .= String "DL3042", "message" .= String "test"]
      decodeStrictText (render (Just result))
        `shouldBe` Just (Array [object (expected 1), object (expected 2 <> ["fixable" .= True])])
