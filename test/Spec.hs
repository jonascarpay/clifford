module Main (main) where

import MultivectorSpec qualified
import Test.Hspec

main :: IO ()
main = hspec $ do
  describe "Multivector" MultivectorSpec.spec
