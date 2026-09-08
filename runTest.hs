-- runTest.hs -- run the Quilt test from GHCi / runghc.
--
-- Usage:  runghc -package bytestring runTest.hs
--
-- This is a thin wrapper around the runTest function in Quilt.hs.

module Main where

import Quilt (runTest)

main :: IO ()
main = runTest
