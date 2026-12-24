{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Test suite for Stack.Script
module Stack.ScriptSpec
  ( main
  , spec
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import           Distribution.Types.PackageName ( mkPackageName )
import           Stack.Prelude
import           Stack.Script ( withoutReexportedModules )
import           Test.Hspec ( Spec, describe, hspec, it, shouldBe )

main :: IO ()
main = hspec spec

spec :: Spec
spec = describe "withoutReexportedModules" $ do
  let bytestring = mkPackageName "bytestring"
      himari = mkPackageName "himari"
      himariExtra = mkPackageName "himari-extra"
      bytestringModules = Map.fromList [("Data.ByteString", [])]

  it "omits a module re-exported from another of the packages" $
    withoutReexportedModules
      ( Map.fromList
          [ (bytestring, bytestringModules)
          , ( himari
            , Map.fromList
                [ ("Himari", [])
                  -- No package is specified for the module that is re-exported,
                  -- so it may be from any dependency.
                , ("Data.ByteString", [mkPackageName "base", bytestring])
                ]
            )
          ]
      )
      `shouldBe` Map.fromList
        [ (bytestring, Set.fromList ["Data.ByteString"])
        , (himari, Set.fromList ["Himari"])
        ]

  it "omits a module re-exported from a package that re-exports it" $
    withoutReexportedModules
      ( Map.fromList
          [ (bytestring, bytestringModules)
          , (himari, Map.fromList [("Data.ByteString", [bytestring])])
          , (himariExtra, Map.fromList [("Data.ByteString", [himari])])
          ]
      )
      `shouldBe` Map.fromList
        [ (bytestring, Set.fromList ["Data.ByteString"])
        , (himari, Set.empty)
        , (himariExtra, Set.empty)
        ]

  it "keeps a module that none of the packages given exposes" $
    -- The bytestring package does not expose the module and the text package,
    -- which does, is not given. For example, it is hidden.
    withoutReexportedModules
      ( Map.fromList
          [ (bytestring, bytestringModules)
          , ( himari
            , Map.fromList [("Data.Text", [bytestring, mkPackageName "text"])]
            )
          ]
      )
      `shouldBe` Map.fromList
        [ (bytestring, Set.fromList ["Data.ByteString"])
        , (himari, Set.fromList ["Data.Text"])
        ]

  it "keeps a module re-exported from a sub-library of the package" $
    withoutReexportedModules
      (Map.fromList [(himari, Map.fromList [("Himari.Internal", [himari])])])
      `shouldBe` Map.fromList [(himari, Set.fromList ["Himari.Internal"])]
