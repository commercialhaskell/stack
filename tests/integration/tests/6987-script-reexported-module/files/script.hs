#!/usr/bin/env stack
-- stack --snapshot ghc-9.12.5 script

-- The ghc-bignum package exposes this module and the base package re-exports
-- it.
import GHC.Num.Integer ( integerLog2 )

main :: IO ()
main = print (integerLog2 1024)
