{-# LANGUAGE DataKinds #-}

module Main (main) where

import Clifford.Algebra
import Clifford.Multivector (Multivector, rev)
import Clifford.Signature (Metric (..), Signature (..))
import Clifford.SymbolicMultivector (SymbolicMultivector, prettyPrint, printSmv)

type PGA2D = SymbolicMultivector (Degenerate :* Positive :* Positive :* SNil)

main :: IO ()
main = do
  let [e0, e1, e2] :: [PGA2D] = basis
  let i = e1 * e2
  printSmv e0
  printSmv $ e0 * e1
  printSmv $ e0 * e1 - e0 * e1 * e2
