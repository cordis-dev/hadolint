module Hadolint.FixSpec (spec) where

import qualified Data.ByteString as ByteString
import Data.Default
import Data.Foldable (toList)
import Data.Text (Text)
import qualified Data.Text as Text
import Hadolint (Configuration (..), analyze, lintIO)
import Hadolint.Fix
import Hadolint.Formatter.Format (Result (..))
import Hadolint.Rule (CheckFailure (..), RuleCode)
import Hadolint.Shell (parseShell)
import Helpers
import Language.Docker.Parser (parseText)
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (hClose, openBinaryTempFile)
import Test.Hspec

spec :: SpecWith ()
spec = do
  describe "Fix" $ do
    it "adds missing switches" $ do
      fixes "DL3014" "RUN apt-get install curl" "RUN apt-get install -y curl"
      fixes "DL3030" "RUN yum install curl" "RUN yum install -y curl"
      fixes "DL3034" "RUN zypper in curl" "RUN zypper -n in curl"
      fixes "DL3034" "RUN zypper --no-refresh in curl" "RUN zypper -n --no-refresh in curl"
      fixes "DL3034" "RUN zypper in -n curl" "RUN zypper -n in -n curl"
      fixes "DL3034" "RUN zypper si patch" "RUN zypper -n si patch"
      fixes "DL3038" "RUN microdnf install curl" "RUN microdnf install -y curl"
      fixes "DL3019" "RUN apk --update add curl" "RUN apk --update add --no-cache curl"
      fixes "DL3042" "RUN python3 -m pip install -U pip" "RUN python3 -m pip install --no-cache-dir -U pip"
      fixes "DL3046" "RUN useradd -u 1234567 me" "RUN useradd -l -u 1234567 me"

    it "fixes all commands of an instruction" $
      fixes
        "DL3042"
        "RUN pip install a && if x; then pip3 install b; fi && echo $(pip install c)"
        "RUN pip install --no-cache-dir a && if x; then pip3 install --no-cache-dir b; fi && echo $(pip install --no-cache-dir c)"

    it "leaves commands alone that are no violations" $
      fixes
        "DL3042"
        "RUN pip install --no-cache-dir a && pip install b"
        "RUN pip install --no-cache-dir a && pip install --no-cache-dir b"

    it "does not touch options that contradict the fix" $ do
      fixesNot "DL3042" "RUN pip install --cache-dir=/cache a"
      fixesNot "DL3019" "RUN apk add --no-network a.apk"

    it "keeps caches that are mounted on purpose" $ do
      fixesNot "DL3009" "RUN --mount=type=cache,target=/var/lib/apt apt-get update && apt-get install -y a"
      fixesNot "DL3019" "RUN --mount=type=cache,target=/etc/apk/cache apk add a"
      fixesNot "DL3032" "RUN --mount=type=cache,target=/var/cache/yum yum install -y a"
      fixesNot "DL3040" "RUN --mount=type=cache,target=/var/cache/dnf dnf install -y a"
      fixesNot "DL3042" "ENV PIP_CACHE_DIR=/cache\nRUN --mount=type=cache,target=/cache pip install a"
      fixes
        "DL3009"
        "RUN --mount=type=cache,target=/var/cache/apt apt-get update && apt-get install -y a"
        "RUN --mount=type=cache,target=/var/cache/apt apt-get update && apt-get install -y a && rm -rf /var/lib/apt/lists/*"

    it "keeps caches the build would fail without" $ do
      fixesNot "DL3019" "RUN apk add --update a && rm /var/cache/apk/*"
      fixes "DL3019" "RUN apk add a && rm -rf /var/cache/apk/*" "RUN apk add --no-cache a && rm -rf /var/cache/apk/*"
      fixesNot "DL3042" "RUN pip install a\nFROM a:1\nCOPY --from=0 /root/.cache /root/.cache"
      fixesNot "DL3042" "RUN pip install a\nFROM a:1\nRUN --mount=type=bind,from=0,source=/root/.cache,target=/c ls /c"
      fixesNot "DL3042" "RUN pip install a && chown -R b /home/b/.cache"
      fixesNot "DL3042" "ENV PIP_CACHE_DIR=/pip\nRUN pip install a\nFROM a:1\nCOPY --from=0 /pip /pip"
      fixesNot "DL3042" "RUN pip install a\nRUN pip cache purge"
      fixesNot "DL3042" "RUN pip install a && pip cache remove a"
      fixes "DL3042" "RUN mkdir -p ~/.cache && pip install a" "RUN mkdir -p ~/.cache && pip install --no-cache-dir a"
      fixesNot "DL3009" (install <> "\nRUN rm -r /var/lib/apt/lists/*")

    it "keeps the apk index if a later command needs it" $ do
      fixesNot "DL3019" "RUN apk add --update a && apk upgrade"
      fixesNot "DL3019" "RUN apk add --update a\nRUN ./setup.sh"
      fixesNot "DL3019" "RUN apk add --update a\nRUN apk fetch b"
      fixesNot "DL3019" "RUN apk add -U a\nRUN <<EOF\napk add b\nEOF"
      fixesNot "DL3019" "RUN apk add --update a\nRUN apk add --no-cache --update b\nRUN ./setup.sh"
      fixes "DL3019" "RUN apk add --update a && apk add b" "RUN apk add --no-cache --update a && apk add --no-cache b"
      fixes "DL3019" "RUN apk update && apk add a\nRUN ./setup.sh" "RUN apk update && apk add --no-cache a\nRUN ./setup.sh"
      fixes
        "DL3019"
        "RUN apk add --update a\nRUN apk update && ./setup.sh"
        "RUN apk add --no-cache --update a\nRUN apk update && ./setup.sh"

    describe "layout" $ do
      it "keeps line breaks, comments and flags" $
        fixes
          "DL3042"
          "RUN --mount=type=secret,id=a \\\n  # pip install\n\n\tpip \\\n\tinstall \\\n  a  # why"
          "RUN --mount=type=secret,id=a \\\n  # pip install\n\n\tpip \\\n\tinstall --no-cache-dir \\\n  a  # why"
      it "keeps Windows line endings" $
        fixes
          "DL3009"
          "RUN apt-get update \\\r\n  && apt-get install -y curl\r"
          "RUN apt-get update \\\r\n  && apt-get install -y curl \\\r\n  && rm -rf /var/lib/apt/lists/*\r"
      it "counts characters, not bytes" $
        fixes "DL3042" "RUN echo 'žą😀' && pip install a" "RUN echo 'žą😀' && pip install --no-cache-dir a"
      it "appends in the style of the script" $ do
        fixes "DL3032" "RUN yum install -y a" "RUN yum install -y a && yum clean all"
        fixes
          "DL3032"
          "RUN yum install -y a && \\\n      yum install -y b"
          "RUN yum install -y a && \\\n      yum install -y b && \\\n      yum clean all"
        fixes
          "DL3032"
          "RUN yum install -y \\\n    a \\\n    b"
          "RUN yum install -y \\\n    a \\\n    b \\\n    && yum clean all"

    describe "appended commands" $ do
      it "are added for every package manager" $ do
        fixes "DL3036" "RUN zypper in -y a" "RUN zypper in -y a && zypper clean"
        fixes "DL3040" "RUN dnf install -y a" "RUN dnf install -y a && dnf clean all"
        fixes "DL3040" "RUN microdnf install -y a" "RUN microdnf install -y a && microdnf clean all"
      it "are not added where they would not run" $ do
        fixesNot "DL3032" "RUN yum install -y a # comment"
        fixesNot "DL3032" "RUN yum install -y a;"
        fixesNot "DL3032" "RUN yum install -y a &"
        fixesNot "DL3032" "RUN yum install -y a; exit 0"
        fixesNot "DL3032" "RUN yum install -y a && exec ./configure"
      it "are not added if the program may be missing" $ do
        fixesNot "DL3040" "RUN dnf install -y a || microdnf install -y a"
        fixesNot "DL3032" "RUN apt-get install -y a || yum install -y a"
        fixesNot "DL3032" "RUN yum install -y a || apt-get install -y a"
        fixesNot "DL3032" "RUN which yum && yum install -y a; echo a"
        fixesNot "DL3032" "RUN if [ -f /etc/centos-release ]; then yum install -y a; fi; echo a"
        fixes "DL3032" "RUN yum install -y a || true" "RUN yum install -y a || true && yum clean all"
        fixes
          "DL3032"
          "RUN yum install -y a || yum install -y --nogpgcheck a"
          "RUN yum install -y a || yum install -y --nogpgcheck a && yum clean all"
        fixes "DL3032" "RUN (cd /a && yum install -y b) && echo c" "RUN (cd /a && yum install -y b) && echo c && yum clean all"
        fixes "DL3032" "RUN yum update && yum install -y a; echo b" "RUN yum update && yum install -y a; echo b && yum clean all"
      it "are not added where they would hide a failure" $ do
        fixesNot "DL3032" "RUN set -e; for p in a b; do yum install -y $p; echo $p; done"
        fixesNot "DL3032" "RUN set -e; { yum install -y a; echo a; } > /log"
        fixesNot "DL3032" "RUN set -e; yum install -y a; . ./setup.sh"
        fixesNot "DL3032" "RUN set -e; yum install -y a; eval \"$B\""
        fixesNot "DL3032" "RUN yum install -y a && source <(curl https://a)"
        fixesNot "DL3032" "RUN set -e; f() { yum install -y a; echo a; }; f"
        fixes
          "DL3032"
          "RUN set -e; for p in a b; do yum install -y $p; done; echo done"
          "RUN set -e; for p in a b; do yum install -y $p; done; echo done && yum clean all"

    describe "unsupported sources" $ do
      it "skips heredocs" $
        fixesNot "DL3042" "RUN <<EOF\npip install a\nEOF"
      it "skips the exec form" $
        fixesNot "DL3042" "RUN [\"pip\", \"install\", \"a\"]"
      it "skips words that are split across lines" $
        fixesNot "DL3042" "RUN pip ins\\\ntall a"
      it "skips other escape characters" $
        edited "DL3042" "# escape=`\nFROM a:1\nRUN pip install a" `shouldBe` Nothing

    describe "DL3009" $ do
      it "cleans up after the last command" $
        fixes
          "DL3009"
          "RUN apt-get update && apt-get install -y a || true"
          "RUN apt-get update && apt-get install -y a || true && rm -rf /var/lib/apt/lists/*"
      it "keeps the lists if the instruction installs nothing" $
        fixesNot "DL3009" "RUN apt-get update"
      it "keeps the lists if a later instruction needs them" $ do
        fixesNot "DL3009" (install <> "\nRUN apt-get install -y b")
        fixesNot "DL3009" (install <> "\nRUN sudo apt-get install -y b")
        fixesNot "DL3009" (install <> "\nRUN bash -c 'apt-get install -y b'")
        fixesNot "DL3009" (install <> "\nRUN bash -c 'apt-get install -y b && apt-get clean'")
        fixesNot "DL3009" (install <> "\nRUN /usr/bin/apt-get install -y b")
        fixesNot "DL3009" (install <> "\nRUN ./setup.sh")
        fixesNot "DL3009" (install <> "\nRUN /bin/bash /setup.sh")
        fixesNot "DL3009" (install <> "\nRUN . /setup.sh")
        fixesNot "DL3009" (install <> "\nRUN source /setup.sh")
        fixesNot "DL3009" (install <> "\nRUN sudo -E -u root bash /setup.sh")
        fixesNot "DL3009" (install <> "\nRUN curl https://a | bash -")
        fixesNot "DL3009" (install <> "\nRUN sh -c \"$(curl https://a)\"")
        fixesNot "DL3009" (install <> "\nRUN /tmp/setup")
        fixesNot "DL3009" (install <> "\nRUN /usr/local/bin/setup")
        fixesNot "DL3009" (install <> "\nRUN bash -c 'cd /src && ./setup'")
        fixesNot "DL3009" (install <> "\nRUN ./bin/setup")
        fixesNot "DL3009" (install <> "\nRUN $SUDO apt-get install -y b")
        fixesNot "DL3009" (install <> "\nRUN \"$APP_HOME/setup\"")
        fixesNot "DL3009" (install <> "\nRUN env A=b ./setup.sh")
        fixesNot "DL3009" (install <> "\nRUN sudo --user root bash /setup.sh")
        fixesNot "DL3009" (install <> "\nRUN sudo A=b ./setup.sh")
        fixesNot "DL3009" (install <> "\nRUN timeout -k 5 60 ./setup.sh")
        fixesNot "DL3009" (install <> "\nRUN nice -n 10 ./setup.sh")
        fixesNot "DL3009" ("FROM a:1 AS a\n" <> install <> "\nFROM a\nRUN apt-get install -y b")
      it "cleans up if the lists are updated before they are needed" $ do
        let others = "\nRUN apt-get update\nRUN apt-get install -y b"
        edited "DL3009" (withStage (install <> others)) `shouldBe` Just (withStage (cleaned <> others))
        fixes "DL3009" (install <> "\nRUN apt-get purge -y b") (cleaned <> "\nRUN apt-get purge -y b")
        fixes "DL3009" (install <> "\nRUN /usr/sbin/useradd b") (cleaned <> "\nRUN /usr/sbin/useradd b")
        fixes "DL3009" (install <> "\nRUN bash -c 'echo b > /etc/b'") (cleaned <> "\nRUN bash -c 'echo b > /etc/b'")

    describe "DL3027" $ do
      it "uses apt-get" $ do
        fixes "DL3027" "RUN apt update && apt -y -o A=b install c" "RUN apt-get update && apt-get -y -o A=b install c"
        fixes "DL3027" "RUN apt upgrade -y" "RUN apt-get upgrade --with-new-pkgs -y"
      it "skips operations apt-get does not have" $ do
        fixesNot "DL3027" "RUN apt update && apt list"
        fixesNot "DL3027" "RUN apt $OPERATION"

    describe "DL4000" $ do
      it "uses a label" $ do
        fixes "DL4000" "MAINTAINER A <a@b.c>" "LABEL maintainer=\"A <a@b.c>\""
        fixes "DL4000" "maintainer \"A\" " "label maintainer=\"A\" "
        fixes "DL4000" "MAINTAINER A \"$B\" C" "LABEL maintainer=\"A \\\"\\$B\\\" C\""
      it "keeps an existing label" $
        fixesNot "DL4000" "MAINTAINER A\nLABEL maintainer=b"

  describe "lintIO" $ do
    it "fixes only the given rules in the file and reports the rest" $
      withDockerfile "FROM a:1\r\nMAINTAINER A\r\nRUN pip install a\r\n" $ \file -> do
        results <- lintIO def ["DL4000"] [file]
        content <- ByteString.readFile file
        content `shouldBe` "FROM a:1\r\nLABEL maintainer=\"A\"\r\nRUN pip install a\r\n"
        [(line, code) | CheckFailure {line, code} <- foldMap (toList . fixable) results] `shouldBe` [(3, "DL3042")]
    it "keeps a byte order mark" $
      withDockerfile "\xEF\xBB\xBF\&FROM a:1\nRUN pip install a\n" $ \file -> do
        _ <- lintIO def ["DL3042"] [file]
        ByteString.readFile file `shouldReturn` "\xEF\xBB\xBF\&FROM a:1\nRUN pip install --no-cache-dir a\n"
    it "does not change files without being told to" $
      withDockerfile "FROM a:1\nRUN pip install a\n" $ \file -> do
        _ <- lintIO def [] [file]
        ByteString.readFile file `shouldReturn` "FROM a:1\nRUN pip install a\n"
    it "keeps appended commands behind options at the same place" $
      withDockerfile "FROM a:1\nRUN apt update && apt -y upgrade\n" $ \file -> do
        _ <- lintIO def ["DL3009", "DL3027"] [file]
        ByteString.readFile file
          `shouldReturn` "FROM a:1\nRUN apt-get update && apt-get -y upgrade --with-new-pkgs && rm -rf /var/lib/apt/lists/*\n"
    it "fixes violations that another fix reveals" $
      withDockerfile "FROM a:1\nRUN apt install a\n" $ \file -> do
        _ <- lintIO def ["DL3014", "DL3027"] [file]
        ByteString.readFile file `shouldReturn` "FROM a:1\nRUN apt-get install -y a\n"
    it "fixes what another fix of the same rule allows" $
      withDockerfile "FROM a:1\nRUN apk add --update a\nRUN apk add b\n" $ \file -> do
        _ <- lintIO def ["DL3019"] [file]
        ByteString.readFile file
          `shouldReturn` "FROM a:1\nRUN apk add --no-cache --update a\nRUN apk add --no-cache b\n"
    it "fixes all rules, but no ignored ones" $
      withDockerfile "FROM a:1\nMAINTAINER A\nRUN apt install a\nRUN pip install a\n" $ \file -> do
        _ <- lintIO def {ignoreRules = ["DL3042"]} ["all"] [file]
        ByteString.readFile file
          `shouldReturn` "FROM a:1\nLABEL maintainer=\"A\"\nRUN apt-get install -y a\nRUN pip install a\n"
    it "respects ignore pragmas" $
      withDockerfile "FROM a:1\n# hadolint ignore=DL3042\nRUN pip install a\n" $ \file -> do
        _ <- lintIO def ["DL3042"] [file]
        ByteString.readFile file `shouldReturn` "FROM a:1\n# hadolint ignore=DL3042\nRUN pip install a\n"
  where
    install = "RUN apt-get update && apt-get install -y a"
    cleaned = install <> " && rm -rf /var/lib/apt/lists/*"

withDockerfile :: ByteString.ByteString -> (FilePath -> IO ()) -> IO ()
withDockerfile content use = do
  directory <- getTemporaryDirectory
  (file, handle) <- openBinaryTempFile directory "Dockerfile"
  ByteString.hPut handle content >> hClose handle
  use file
  removeFile file

-- | The source after fixing one rule, if there is anything to fix.
edited :: RuleCode -> Text -> Maybe Text
edited rule source =
  case filter isWanted (findFixes source (map (fmap parseShell) dockerfile) (analyze def dockerfile)) of
    [] -> Nothing
    found -> Just (applyFixes found source)
  where
    isWanted Fix {failure = CheckFailure {code}} = code == rule
    dockerfile = either (error . show) id (parseText source)

fixes :: HasCallStack => RuleCode -> Text -> Text -> Expectation
fixes rule source expected = do
  edited rule (withStage source) `shouldBe` Just (withStage expected)
  let ?config = def
  ruleCatchesNot rule (withStage expected)

fixesNot :: HasCallStack => RuleCode -> Text -> Expectation
fixesNot rule source = do
  let ?config = def
  ruleCatches rule (withStage source)
  edited rule (withStage source) `shouldBe` Nothing

withStage :: Text -> Text
withStage instructions = Text.unlines ["FROM debian:12", instructions]
