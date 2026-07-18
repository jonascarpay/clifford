{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Clifford.Multivector (Multivector, basisBladeList, basisList, cdot, regressive)
import Clifford.Signature (Metric (..), Signature (..))
import Clifford.SymbolicMultivector (Subscripted, SymbolicMultivector, forGrades, printSmv, subscripted)

type PGA2D = (Degenerate :* Positive :* Positive :* SNil)

type Vec = SymbolicMultivector Subscripted PGA2D

data Line2D a = Line2D
  { w :: a,
    x :: a,
    y :: a
  }
  deriving stock (Show, Functor, Foldable, Traversable)

data Point2D a = Point2D
  { wx :: a,
    wy :: a,
    xy :: a
  }
  deriving stock (Show, Functor, Foldable, Traversable)

extract :: (Num a, Functor f) => f (Multivector σs a) -> Multivector σs a -> f a
extract p mv = fmap (cdot mv) p

main :: IO ()
main = do
  let [w, x, y] = basisList :: [Vec]
      la = forGrades (subscripted "la") (== 1) :: Vec
      lb = forGrades (subscripted "lb") (== 1) :: Vec

      pa = forGrades (subscripted "pa") (== 2) :: Vec
      pb = forGrades (subscripted "pb") (== 2) :: Vec

      lineBasis = Line2D w x y
      pointBasis = Point2D (w * x) (w * y) (x * y)

  -- printSmv $ join pa pb
  printSmv $ la
  printSmv $ w
  print $ extract lineBasis $ regressive pa pb
  print $ basisBladeList @PGA2D
