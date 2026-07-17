{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Clifford.Multivector (join, meet)
import Clifford.Signature (Metric (..), Signature (..))
import Clifford.SymbolicMultivector (Subscripted, SymbolicMultivector, forGrades, printSmv, subscripted)

type PGA2D = (Degenerate :* Positive :* Positive :* SNil)

type Vec = SymbolicMultivector Subscripted PGA2D

main :: IO ()
main = do
  let la = forGrades (subscripted "la") (== 1) :: Vec
      lb = forGrades (subscripted "lb") (== 1) :: Vec

      pa = forGrades (subscripted "pa") (== 2) :: Vec
      pb = forGrades (subscripted "pb") (== 2) :: Vec

  printSmv $ meet la pa
  printSmv $ join lb pb
