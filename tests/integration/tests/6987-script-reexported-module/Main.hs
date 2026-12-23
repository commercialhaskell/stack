-- Stack's script interpreter deduces a package from the name of a module that
-- is also re-exported by another package.
--
-- See: https://github.com/commercialhaskell/stack/issues/6987

import           StackTest

main :: IO ()
main = stack ["script.hs"]
