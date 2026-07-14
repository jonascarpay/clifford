{-# LANGUAGE DataKinds #-}

module Main (main) where

import Clifford.Algebra
import Clifford.Multivector (Multivector)
import Clifford.Signature (Metric (..), Signature (..))

type PGA2D = Multivector (Degenerate :* Positive :* Positive :* SNil) Double

main :: IO ()
main = do
  let [e0, e1, e2] :: [PGA2D] = basis
  let i = e1 * e2
  print e0
  print e1
  print e2
  print (e1 * e2)
  print (e2 * e1)
  print (e0 * e0)
  print (e0 * e0)
  print (i * i)
