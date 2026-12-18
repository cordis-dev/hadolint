module Hadolint.Rule.DL3042Spec (spec) where

import Data.Default
import Data.Text as Text
import Helpers
import Test.Hspec


spec :: SpecWith ()
spec = do
  let ?config = def

  describe "DL3042 - Avoid cache directory with `pip install --no-cache-dir <package>`." $ do
    it "pip2 --no-cache-dir not used" $ do
      ruleCatches "DL3042" "RUN pip2 install MySQL_python"
      onBuildRuleCatches "DL3042" "RUN pip2 install MySQL_python"
    it "pip3 --no-cache-dir not used" $ do
      ruleCatches "DL3042" "RUN pip3 install MySQL_python"
      onBuildRuleCatches "DL3042" "RUN pip3 install MySQL_python"
    it "pip --no-cache-dir not used" $ do
      ruleCatches "DL3042" "RUN pip install MySQL_python"
      onBuildRuleCatches "DL3042" "RUN pip install MySQL_python"
    it "pip2 --no-cache-dir used" $ do
      ruleCatchesNot "DL3042" "RUN pip2 install MySQL_python --no-cache-dir"
      onBuildRuleCatchesNot "DL3042" "RUN pip2 install MySQL_python --no-cache-dir"
    it "pip3 --no-cache-dir used" $ do
      ruleCatchesNot "DL3042" "RUN pip3 install --no-cache-dir MySQL_python"
      onBuildRuleCatchesNot "DL3042" "RUN pip3 install --no-cache-dir MySQL_python"
    it "pip --no-cache-dir used" $ do
      ruleCatchesNot "DL3042" "RUN pip install MySQL_python --no-cache-dir"
      onBuildRuleCatchesNot "DL3042" "RUN pip install MySQL_python --no-cache-dir"
    it "don't match on pipx" $ do
      ruleCatchesNot "DL3042" "RUN pipx install software"
      onBuildRuleCatchesNot "DL3042" "Run pipx install software"
    it "don't match on pipenv" $ do
      ruleCatchesNot "DL3042" "RUN pipenv install library"
      onBuildRuleCatchesNot "DL3042" "RUN pipenv install library"

    -- ENV won't work with the onBuildRuleCatches[Not] wrapper:
    it "respect ENV PIP_NO_CACHE_DIR with truthy values" $ do
      ruleCatchesNot "DL3042" "ENV PIP_NO_CACHE_DIR=1\nRUN pip install MySQL_python"
      ruleCatchesNot "DL3042" "ENV PIP_NO_CACHE_DIR=on\nRUN pip install MySQL_python"
      ruleCatchesNot "DL3042" "ENV PIP_NO_CACHE_DIR=yes\nRUN pip install MySQL_python"
      ruleCatchesNot "DL3042" "ENV PIP_NO_CACHE_DIR=true\nRUN pip install MySQL_python"
    it "respect RUN PIP_NO_CACHE_DIR=... with truthy values" $ do
      ruleCatchesNot "DL3042" "RUN PIP_NO_CACHE_DIR=1 pip install MySQL_python"
      ruleCatchesNot "DL3042" "RUN PIP_NO_CACHE_DIR=on pip install MySQL_python"
      ruleCatchesNot "DL3042" "RUN PIP_NO_CACHE_DIR=yes pip install MySQL_python"
      ruleCatchesNot "DL3042" "RUN PIP_NO_CACHE_DIR=true pip install MySQL_python"
    it "respect RUN export PIP_NO_CACHE_DIR=... with truthy values" $ do
      ruleCatchesNot "DL3042" "RUN export PIP_NO_CACHE_DIR=1 && pip install MySQL_python"
      ruleCatchesNot "DL3042" "RUN export PIP_NO_CACHE_DIR=on && pip install MySQL_python"
      ruleCatchesNot "DL3042" "RUN export PIP_NO_CACHE_DIR=yes && pip install MySQL_python"
      ruleCatchesNot "DL3042" "RUN export PIP_NO_CACHE_DIR=true && pip install MySQL_python"
    it "pip also disables the cache for ENV PIP_NO_CACHE_DIR with falsy values" $ do
      ruleCatchesNot "DL3042" "ENV PIP_NO_CACHE_DIR=0\nRUN pip install MySQL_python"
      ruleCatchesNot "DL3042" "ENV PIP_NO_CACHE_DIR=off\nRUN pip install MySQL_python"
      ruleCatchesNot "DL3042" "ENV PIP_NO_CACHE_DIR=no\nRUN pip install MySQL_python"
      ruleCatchesNot "DL3042" "ENV PIP_NO_CACHE_DIR=false\nRUN pip install MySQL_python"
    it "pip also disables the cache for RUN PIP_NO_CACHE_DIR=... with falsy values" $ do
      ruleCatchesNot "DL3042" "RUN PIP_NO_CACHE_DIR=0 pip install MySQL_python"
      ruleCatchesNot "DL3042" "RUN PIP_NO_CACHE_DIR=off pip install MySQL_python"
      ruleCatchesNot "DL3042" "RUN PIP_NO_CACHE_DIR=no pip install MySQL_python"
      ruleCatchesNot "DL3042" "RUN PIP_NO_CACHE_DIR=false pip install MySQL_python"
    it "pip also disables the cache for RUN export PIP_NO_CACHE_DIR=... with falsy values" $ do
      ruleCatchesNot "DL3042" "RUN export PIP_NO_CACHE_DIR=0 && pip install MySQL_python"
      ruleCatchesNot "DL3042" "RUN export PIP_NO_CACHE_DIR=off && pip install MySQL_python"
      ruleCatchesNot "DL3042" "RUN export PIP_NO_CACHE_DIR=no && pip install MySQL_python"
      ruleCatchesNot "DL3042" "RUN export PIP_NO_CACHE_DIR=false && pip install MySQL_python"

    it "respect quoted PIP_NO_CACHE_DIR values" $ do
      ruleCatchesNot "DL3042" "ENV PIP_NO_CACHE_DIR=\"off\"\nRUN pip install MySQL_python"
      ruleCatchesNot "DL3042" "RUN export PIP_NO_CACHE_DIR='1'; pip install MySQL_python"
    it "an empty or invalid PIP_NO_CACHE_DIR does not disable the cache" $ do
      ruleCatches "DL3042" "ENV PIP_NO_CACHE_DIR=\"\"\nRUN pip install MySQL_python"
      ruleCatches "DL3042" "RUN PIP_NO_CACHE_DIR= pip install MySQL_python"
      ruleCatches "DL3042" "ENV PIP_NO_CACHE_DIR=2\nRUN pip install MySQL_python"
    it "respect ARG PIP_NO_CACHE_DIR in the same stage" $ do
      ruleCatchesNot "DL3042" "FROM python:3\nARG PIP_NO_CACHE_DIR=1\nRUN pip install six"
      ruleCatches "DL3042" "ARG PIP_NO_CACHE_DIR=1\nFROM python:3\nRUN pip install six"
    it "abbreviated --no-cache-dir used" $ do
      ruleCatchesNot "DL3042" "RUN pip install --no-cache MySQL_python"
      onBuildRuleCatchesNot "DL3042" "RUN pip install --no-cache MySQL_python"
      ruleCatches "DL3042" "RUN apk add --no-cache py3-pip && pip install MySQL_python"
      ruleCatches "DL3042" "RUN pip install --no-clean MySQL_python"
    it "ok when the cache is cleared after the install" $ do
      ruleCatchesNot "DL3042" "RUN pip install six && pip cache purge"
      ruleCatchesNot "DL3042" "RUN pip install six && python3 -m pip cache purge"
      ruleCatchesNot "DL3042" "RUN pip install six && rm -rf /root/.cache"
      ruleCatchesNot "DL3042" "RUN pip install six && rm -rf ~/.cache/pip"
      ruleCatchesNot "DL3042" "RUN pip install six && rm -rf $HOME/.cache/*"
      ruleCatchesNot "DL3042" "RUN pip install six && rm -rf ${HOME}/.cache/pip"
    it "not ok when the cache is not cleared after the last install" $ do
      ruleCatches "DL3042" "RUN pip cache purge && pip install six"
      ruleCatches "DL3042" "RUN pip install six && pip cache purge && pip install flask"
      ruleCatches "DL3042" "RUN pip install six && rm -rf /root/.cache/uv"
      ruleCatches "DL3042" "RUN pip install six\nRUN pip cache purge"

    it "don't trigger if PIP_NO_CACHE_DIR is inherited" $
      let dockerFile = Text.unlines
            [ "FROM debian:buster as base",
              "ENV PIP_NO_CACHE_DIR=1",
              "FROM base",
              "RUN pip install six"
            ]
       in do
        ruleCatchesNot "DL3042" dockerFile
    it "trigger if PIP_NO_CACHE_DIR is not inherited" $
      let dockerFile = Text.unlines
            [ "FROM debian:buster as base",
              "ENV PIP_NO_CACHE_DIR=1",
              "FROM debian:buster",
              "RUN pip install six"
            ]
       in do
        ruleCatches "DL3042" dockerFile

    it "ok with cache mount in cache dir" $
      let line = "RUN --mount=type=cache,target=/root/.cache/pip pip install foobar"
      in do
        ruleCatchesNot "DL3042" line
        onBuildRuleCatchesNot "DL3042" line

    it "ok with tmpfs mount in cache dir" $
      let line = "RUN --mount=type=tmpfs,target=/root/.cache/pip pip install foobar"
      in do
        ruleCatchesNot "DL3042" line
        onBuildRuleCatchesNot "DL3042" line

    it "don't trigger if PIP_NO_CACHE_DIR is inherited from a stage picked by a variable" $
      let dockerFile = Text.unlines
            [ "FROM debian:buster as base-amd64",
              "ENV PIP_NO_CACHE_DIR=1",
              "FROM base-${TARGETARCH}",
              "RUN pip install six"
            ]
       in do
        ruleCatchesNot "DL3042" dockerFile

    it "ok with cache mount of the parent of the cache dir" $ do
      ruleCatchesNot "DL3042" "RUN --mount=type=cache,target=/root/.cache pip install foobar"
      ruleCatchesNot "DL3042" "RUN --mount=type=cache,target=/root/.cache/ pip install foobar"
      ruleCatches "DL3042" "RUN --mount=type=cache,target=/root/.cache/uv pip install foobar"

    it "PIP_NO_CACHE_DIR only covers its own command unless it is exported" $ do
      ruleCatches "DL3042" "RUN PIP_NO_CACHE_DIR=1 pip install six && pip install flask"
      ruleCatches "DL3042" "RUN pip install six && export PIP_NO_CACHE_DIR=1"
      ruleCatchesNot "DL3042" "RUN PIP_NO_CACHE_DIR=1 pip install six && PIP_NO_CACHE_DIR=1 pip install flask"
      ruleCatchesNot "DL3042" "RUN export PIP_NO_CACHE_DIR=1 && pip install six && pip install flask"
      ruleCatchesNot "DL3042" "RUN export FOO=bar PIP_NO_CACHE_DIR=1; pip install six"
      ruleCatchesNot "DL3042" "RUN export \"PIP_NO_CACHE_DIR=1\" && pip install six"
      ruleCatchesNot "DL3042" "RUN PIP_NO_CACHE_DIR=1; export PIP_NO_CACHE_DIR; pip install six"
      ruleCatchesNot "DL3042" "RUN set PIP_NO_CACHE_DIR=1&& pip install six"
      ruleCatchesNot "DL3042" "RUN SET PIP_NO_CACHE_DIR=1&& pip install six"
      ruleCatchesNot "DL3042" "RUN $env:PIP_NO_CACHE_DIR=1; pip install six"
      ruleCatchesNot "DL3042" "RUN $Env:PIP_NO_CACHE_DIR=1; pip install six"
      ruleCatchesNot "DL3042" "RUN set -ex; export PIP_NO_CACHE_DIR=1; if true; then pip install six; fi"
      ruleCatchesNot "DL3042" "RUN <<EOF\nexport PIP_NO_CACHE_DIR=1\npip install six\nEOF"

    it "respect a global ARG PIP_NO_CACHE_DIR that the stage redeclares" $ do
      ruleCatchesNot "DL3042" "ARG PIP_NO_CACHE_DIR=1\nFROM python:3\nARG PIP_NO_CACHE_DIR\nRUN pip install six"
      ruleCatchesNot "DL3042" "ARG PIP_NO_CACHE_DIR=1\nFROM debian:12\nFROM python:3\nARG PIP_NO_CACHE_DIR\nRUN pip install six"
      ruleCatches "DL3042" "ARG PIP_NO_CACHE_DIR\nFROM python:3\nARG PIP_NO_CACHE_DIR\nRUN pip install six"
      ruleCatches "DL3042" "FROM python:3 AS a\nARG PIP_NO_CACHE_DIR=1\nFROM python:3\nARG PIP_NO_CACHE_DIR\nRUN pip install six"

    it "respect a command that configures pip without a cache" $ do
      ruleCatchesNot "DL3042" "RUN printf '%s\\n' '[global]' 'no-cache-dir=true' > /etc/pip.conf && python3 -m pip install six"
      ruleCatchesNot "DL3042" "RUN pip config set global.no-cache-dir true && pip install six"
      ruleCatchesNot "DL3042" "RUN echo 'NO-CACHE-DIR = 1' >> /etc/pip.conf\nRUN pip install six"
      ruleCatchesNot "DL3042" "RUN <<EOF\nprintf '%s\\n' '[global]' 'no-cache-dir=true' > /etc/pip.conf\npython3 get-pip.py\npython3 -m pip install six\nEOF"
      ruleCatches "DL3042" "RUN pip install six && pip config set global.no-cache-dir true"
      ruleCatches "DL3042" "RUN pip install --no-cache-dir six && pip install flask"
      ruleCatchesNot "DL3042" "RUN pip config --global set global.no-cache-dir true && pip install six"
      ruleCatches "DL3042" "RUN pip download --no-cache-dir -d /wheels six && pip install six"
      ruleCatches "DL3042" "RUN python -m pip --no-cache-dir install six\nRUN python -m pip install flask"
      ruleCatches "DL3042" "RUN uv pip install --no-cache-dir six\nRUN pip install flask"
      ruleCatches "DL3042" "RUN pip config unset global.no-cache-dir && pip install six"
      ruleCatches "DL3042" "FROM python:3 AS a\nRUN pip config set global.no-cache-dir true\nFROM python:3\nRUN pip install six"
