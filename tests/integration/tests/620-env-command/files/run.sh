#!/usr/bin/env bash

set -euxo pipefail

eval `stack --snapshot lts-25.1 config env`
ghc Main.hs
