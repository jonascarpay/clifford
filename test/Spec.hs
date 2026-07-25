module Main (main) where

import ExprSpec qualified
import MultivectorSpec qualified
import Test.Hspec

main :: IO ()
main = hspec $ do
  describe "Expr" ExprSpec.spec
  describe "Multivector" MultivectorSpec.spec
