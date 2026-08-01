{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Clifford.CodeGen
import Clifford.Multivector
import Clifford.Polynomial (Polynomial)
import Clifford.Signature
import Clifford.SymbolicMultivector
import Control.Monad

type Vec = SymbolicMultivector PGA2D Subscripted

data Scalar2D a = Scalar2D
  { s :: a
  }
  deriving stock (Show, Functor, Foldable, Traversable)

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

data Pseudoscalar a = Pseudoscalar
  { wxy :: a
  }
  deriving stock (Show, Functor, Foldable, Traversable)

data Struct var σs = Struct
  { name :: String,
    blades :: [MV σs (Polynomial var Int)]
  }

main :: IO ()
main = do
  let [w, x, y] = basisVectors @PGA2D
      la = forGrade (subscripted "la") 1 :: Vec
      lb = forGrade (subscripted "lb") 1 :: Vec

      pa = forGrade (subscripted "pa") 2 :: Vec
      pb = forGrade (subscripted "pb") 2 :: Vec

      scalarbasis = [1]
      lineBasis = [w, x, y]
      pointBasis = [w * x, w * y, x * y]
      pseudoscalarBasis = [w * x * y]
      motor = 1 : pointBasis

  forM_
    [ lineBasis
    ]
    $ \a -> do
      undefined
