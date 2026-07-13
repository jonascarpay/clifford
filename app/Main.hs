{-# LANGUAGE DataKinds #-}

module Main (main) where

import Clifford.Multivector (Multivector)
import Clifford.Signature (Metric (..), Signature (..))
import Linear.Vector (zero)

-- A 2D Euclidean multivector, all coefficients zero.
example :: Multivector (Positive :* Positive :* SNil) Double
example = zero

main :: IO ()
main = print example
