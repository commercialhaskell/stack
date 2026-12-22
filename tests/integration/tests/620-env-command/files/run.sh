#!/usr/bin/env bash

set -euxo pipefail

eval `stack --snapshot lts-25.2 config env`
ghc Main.hs
