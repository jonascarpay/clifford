{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Clifford.Multivector (join, meet)
import Clifford.Signature (Metric (..), Signature (..))
import Clifford.SymbolicMultivector (SymbolicMultivector, forGrades, printSmv)
import Data.String (IsString)

type PGA2D = SymbolicMultivector SString (Degenerate :* Positive :* Positive :* SNil)

newtype SString = SString String
  deriving newtype (Eq, Ord, IsString)

instance Show SString where
  show (SString s) = s

main :: IO ()
main = do
  let la = forGrades "la" (== 1) :: PGA2D
      lb = forGrades "lb" (== 1) :: PGA2D

      pa = forGrades "pa" (== 2) :: PGA2D
      pb = forGrades "pb" (== 2) :: PGA2D

  printSmv $ meet la pa
  printSmv $ join lb pb
