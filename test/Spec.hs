module Main (main) where

import MultivectorSpec qualified
import PolynomialSpec qualified
import Test.Hspec

main :: IO ()
main = hspec $ do
  describe "Multivector" MultivectorSpec.spec
  describe "Polynomial" PolynomialSpec.spec
