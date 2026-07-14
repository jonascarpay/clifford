{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Clifford.Algebra (CliffordAlgebra (lcontr))
import Clifford.Multivector (Multivector, regressive, wedge)
import Clifford.Signature (Metric (..), Signature (..))
import Clifford.SymbolicMultivector (SymbolicMultivector, generateGraded, printSmv)
import Data.String (IsString)

type PGA2D = SymbolicMultivector SString (Degenerate :* Positive :* Positive :* SNil)

newtype SString = SString String
  deriving newtype (Eq, Ord, IsString)

instance Show SString where
  show (SString s) = s

meet :: (Num a) => Multivector σs a -> Multivector σs a -> Multivector σs a
meet = wedge

join :: (Num a) => Multivector σs a -> Multivector σs a -> Multivector σs a
join = regressive

project :: (CliffordAlgebra (Multivector σs), Num a) => Multivector σs a -> Multivector σs a -> Multivector σs a
project = lcontr

main :: IO ()
main = do
  let la = generateGraded "la" (== 1) :: PGA2D
      lb = generateGraded "lb" (== 1) :: PGA2D

      pa = generateGraded "pa" (== 2) :: PGA2D
      pb = generateGraded "pb" (== 2) :: PGA2D

  printSmv $ wedge la pa
  printSmv $ join la pa
  printSmv $ project la pa
