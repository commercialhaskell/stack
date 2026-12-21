-- | Stack can override the compiler specified in a snapshot.

import           Control.Monad ( unless )
import           StackTest

main :: IO ()
main = stackCheckStdout ["exec", "--", "ghc", "--numeric-version"] $ \ver ->
  -- get rid of the newline character
  unless (concat (lines ver) == "9.12.5") $
    error $ "Invalid version: " ++ show ver
