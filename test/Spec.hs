{-# LANGUAGE DataKinds #-}

module Main (main) where

import Clifford.Multivector (Multivector, dual, rev, undual, wedge)
import Clifford.Polynomial (Polynomial)
import Clifford.Signature (Metric (..), Signature (..))
import Clifford.SymbolicMultivector (generateGraded)
import Data.Foldable (for_)
import Linear qualified
import Test.Hspec

type Var = (Int, Int)

type TestMV σs = Multivector σs (Polynomial Var Int)

generic :: forall σs. (Applicative (Multivector σs)) => Int -> TestMV σs
generic namespace = generateGraded namespace (const True)

-- | 2D projective geometric algebra: one degenerate and two positive
-- generators, i.e. an 8-dimensional algebra.
type PGA2D = TestMV (Degenerate :* Positive :* Positive :* SNil)

-- Three algebraically independent generic multivectors to test laws with.
a, b, c :: PGA2D
a = generic 0
b = generic 1
c = generic 2

main :: IO ()
main = hspec $ do
  describe "geometric product" $ do
    it "is associative" $
      (a * b) * c `shouldBe` a * (b * c)
    it "left-distributes over addition" $
      a * (b + c) `shouldBe` a * b + a * c
    it "right-distributes over addition" $
      (a + b) * c `shouldBe` a * c + b * c
    it "has 1 as a left identity" $
      1 * a `shouldBe` a
    it "has 1 as a right identity" $
      a * 1 `shouldBe` a

  describe "reverse" $ do
    it "is an involution" $
      rev (rev a) `shouldBe` a
    it "is an anti-automorphism of the geometric product" $
      rev (a * b) `shouldBe` rev b * rev a

  describe "wedge product" $ do
    it "is associative" $
      wedge (wedge a b) c `shouldBe` wedge a (wedge b c)
    it "distributes over addition" $
      wedge a (b + c) `shouldBe` wedge a b + wedge a c

  -- This is metric-sensitive and should be tested for multiple
  describe "dual" $ do
    it "satisfies `m * dual m == i` for every basis blade" $ do
      let blades = Linear.basis :: [PGA2D]
          i = last blades
      for_ blades $ \m ->
        m * dual m `shouldBe` i
  describe "undual" $ do
    it "inverts the dual" $ undual (dual a) `shouldBe` a
    it "satisfies `undual m * m == i` for every basis blade" $ do
      let blades = Linear.basis :: [PGA2D]
          i = last blades
      for_ blades $ \m ->
        undual m * m `shouldBe` i
