{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

module MultivectorSpec (spec) where

import Clifford.Multivector (Multivector, basisBlades, basisVectors, lcompl, mkScalar, rcompl, rev, wedge)
import Clifford.Polynomial (Polynomial, pvar)
import Clifford.Signature (KnownSignature, PGA2D, VGA2D)
import Clifford.SymbolicMultivector (SymbolicMultivector, forGrades)
import Control.Monad (forM_)
import Data.Foldable (for_)
import Test.Hspec

type TestMV σs = SymbolicMultivector (Int, Int) σs

generic :: forall σs. (KnownSignature σs) => Int -> TestMV σs
generic namespace = forGrades [(namespace, ix) | ix <- [0 ..]] (const True)

type Vec = TestMV PGA2D

-- Three free/independent generic multivectors
a, b, c :: Vec
a = generic 0
b = generic 1
c = generic 2

spec :: Spec
spec = do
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
      let blades = basisBlades :: [Vec]
          i = last blades
      for_ blades $ \m ->
        m * rcompl m `shouldBe` i
  describe "lcompl" $ do
    it "inverts the rcompl" $ lcompl (rcompl a) `shouldBe` a
    it "satisfies `lcompl m * m == i` for every basis blade" $ do
      let blades = basisBlades :: [Vec]
          i = last blades
      for_ blades $ \m ->
        lcompl m * m `shouldBe` i

  describe "show" $ do
    forM_ showExamples $ \(val, str) -> it str $ show val `shouldBe` str
    forM_ symbolicExamples $ \(val, str) -> it str $ show val `shouldBe` str

showExamples :: [(Multivector VGA2D Int, String)]
showExamples =
  [ (0, "0"),
    (1, "1"),
    (e0, "e₀"),
    (-e0, "-e₀"),
    (2 * e0, "2 e₀"),
    (e0 + e1, "e₀ + e₁"),
    (e0 - e1, "e₀ - e₁"),
    (1 + e0 * e1, "1 + e₀₁"),
    ((1 + e0) * (1 + e1), "1 + e₀ + e₁ + e₀₁")
  ]
  where
    [e0, e1] = basisVectors

-- | A multivector of polynomials, where the coefficient has to parenthesize itself.
symbolicExamples :: [(Multivector VGA2D (Polynomial Int Var), String)]
symbolicExamples =
  [ (x * e0, "x e₀"),
    ((x + y) * e0, "(x + y) e₀"),
    (x * e0 + y * e0, "(x + y) e₀"),
    ((x - y) * e0, "(x - y) e₀"),
    ((-x) * e0, "-x e₀"),
    ((x * x) * e0, "x² e₀"),
    (x * e0 + y * e1, "x e₀ + y e₁"),
    (x * e0 - y * e1, "x e₀ - y e₁"),
    ((x + y) * e0 * e1, "(x + y) e₀₁")
  ]
  where
    [e0, e1] = basisVectors
    x = mkScalar $ pvar X
    y = mkScalar $ pvar Y

data Var = X | Y
  deriving stock (Eq, Ord)

instance Show Var where
  show X = "x"
  show Y = "y"
