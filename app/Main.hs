{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Clifford.Algebra (CliffordAlgebra (lcontr, rcontr))
import Clifford.Multivector (Grades (..), join, meet, splitGrades)
import Clifford.Signature (Metric (..), Signature (..))
import Clifford.SymbolicMultivector (SymbolicMultivector, forGrades, printSmv)
import Data.String (IsString)

type PGA2D = SymbolicMultivector SString (Degenerate :* Positive :* Positive :* SNil)

newtype SString = SString String
  deriving newtype (Eq, Ord, IsString)

instance Show SString where
  show (SString s) = s

printGrades :: (Show a) => Grades (Degenerate :* Positive :* Positive :* SNil) a -> String
printGrades (GS i (GS p (GS l (G0 s)))) = unlines $ [show s, show l, show p, show i]

main :: IO ()
main = do
  let la = forGrades "la" (== 1) :: PGA2D
      lb = forGrades "lb" (== 1) :: PGA2D

      pa = forGrades "pa" (== 2) :: PGA2D
      pb = forGrades "pb" (== 2) :: PGA2D

  printSmv $ meet la pa
  printSmv $ join lb pb
  printSmv $ lcontr lb pb
  printSmv $ rcontr lb pb
  putStrLn $ printGrades $ splitGrades $ lcontr lb pb
