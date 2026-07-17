{-# LANGUAGE DataKinds #-}

module Main (main) where

import Clifford.Multivector (Multivector, lcompl, rcompl, rev, wedge)
import Clifford.Polynomial (Polynomial)
import Clifford.Signature (KnownSignature, Metric (..), Signature (..))
import Clifford.SymbolicMultivector (forGrades)
import Data.Foldable (for_)
import Linear qualified
import Test.Hspec

type Var = (Int, Int)

type TestMV σs = Multivector σs (Polynomial Var Int)

generic :: forall σs. (KnownSignature σs) => Int -> TestMV σs
generic namespace = forGrades [(namespace, ix) | ix <- [0 ..]] (const True)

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
  describe "rcompl" $ do
    it "satisfies `m * rcompl m == i` for every basis blade" $ do
      let blades = Linear.basis :: [PGA2D]
          i = last blades
      for_ blades $ \m ->
        m * rcompl m `shouldBe` i
  describe "lcompl" $ do
    it "inverts the rcompl" $ lcompl (rcompl a) `shouldBe` a
    it "satisfies `lcompl m * m == i` for every basis blade" $ do
      let blades = Linear.basis :: [PGA2D]
          i = last blades
      for_ blades $ \m ->
        lcompl m * m `shouldBe` i
