-- Stack warns when a project package and a local extra-dep have an executable
-- component of the same name.
--
-- See: https://github.com/commercialhaskell/stack/issues/6504

import           Control.Monad ( unless )
import           Data.List ( isInfixOf )
import           StackTest

main :: IO ()
main = do
  -- Only the executable of the local extra-dep is built:
  stackCheckStderr
    ["build", "myPackageB"]
    (expectMessage othersMessage)
  -- Only the executable of the project package is built:
  stackCheckStderr
    ["build", "myPackageA"]
    (expectMessage othersMessage)
  -- Both are built, the local extra-dep as a dependency:
  stack ["purge"]
  stackCheckStderr
    ["build", "myPackageA"]
    (expectMessage severalMessage)

expectMessage :: String -> String -> IO ()
expectMessage msg stderr =
  unless (msg `isInfixOf` stderr)
  (error $ "Expected a warning: \n" ++ show msg)

-- Use short message fragment because prettyWarn formatting and colour
severalMessage = "Building several executables with the same name:"

-- Use short message fragment because prettyWarn formatting and colour
othersMessage = "Other executables with the same name"
