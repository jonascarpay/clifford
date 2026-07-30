{-# LANGUAGE DerivingStrategies #-}

module PolynomialSpec (spec) where

import Clifford.Notation (ringFold)
import Clifford.Polynomial (Polynomial, pevaluate, pfold, plist, pscalar, pscale, psubst, pvar)
import Control.Monad (forM_)
import GHC.Generics (Generic)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck

data Var = X | Y | Z
  deriving stock (Eq, Ord, Generic)

instance Show Var where
  show X = "x"
  show Y = "y"
  show Z = "z"

instance Arbitrary Var where
  arbitrary = elements [X, Y, Z]

instance CoArbitrary Var

newtype P = P {unP :: Polynomial Int Var}
  deriving newtype (Eq, Ord, Num, Show)

instance Arbitrary P where
  arbitrary = P . sum <$> resize 4 (listOf term)
    where
      term = do
        c <- choose (-3, 3)
        vs <- resize 3 (listOf arbitrary)
        pure $ pscale c (product (pvar <$> vs))

  -- Shrink by dropping whole terms.
  shrink (P p) = [P (rebuild ts) | ts <- shrinkList (const []) (plist p)]
    where
      rebuild = sum . fmap (\(c, vs) -> pscale c (product [pvar v ^ n | (v, n) <- vs]))

spec :: Spec
spec = do
  ordSpec
  numSpec
  substSpec
  foldSpec
  showSpec

ordSpec :: Spec
ordSpec = describe "Ord" $ do
  prop "preserves integer ordering" $ \a b -> compare (fromInteger a :: P) (fromInteger b) === compare a b
  prop "is reflexive" $ \(P a) -> compare a a === EQ
  prop "is total" $ \(P a) (P b) -> a <= b || b <= a
  prop "is transitive" $ \(P a) (P b) (P c) -> a <= b && b <= c ==> a <= c
  prop "is antisymmetric" $ \(P a) (P b) -> (a <= b && b <= a) === (a == b)
  prop "reverses under negation" $ \(P a) (P b) -> compare a b === compare (negate b) (negate a)
  prop "is translation invariant" $ \(P a) (P b) (P c) -> compare (a + c) (b + c) === compare a b

  -- This is the property `flipNegative` relies on to detect a leading minus.
  prop "is negative when the leading term is" $ \a ->
    ((a :: P) < 0) === case plist (unP a) of
      (c, _) : _ -> c < 0
      [] -> False

numSpec :: Spec
numSpec = describe "Num" $ do
  prop "+ is associative" $ \a b c -> ((a :: P) + b) + c === a + (b + c)
  prop "+ is commutative" $ \a b -> (a :: P) + b === b + a
  prop "* is associative" $ \a b c -> ((a :: P) * b) * c === a * (b * c)
  prop "* is commutative" $ \a b -> (a :: P) * b === b * a
  prop "* distributes over +" $ \a b c -> (a :: P) * (b + c) === a * b + a * c
  prop "0 is the additive identity" $ \a -> (a :: P) + 0 === a
  prop "1 is the multiplicative identity" $ \a -> (a :: P) * 1 === a
  prop "0 annihilates" $ \a -> (a :: P) * 0 === 0
  prop "negate is the additive inverse" $ \a -> (a :: P) - a === 0
  prop "+-homomorphism" $ \a b -> (fromInteger a :: P) + fromInteger b === fromInteger (a + b)
  prop "*-homomorphism" $ \a b -> (fromInteger a :: P) * fromInteger b === fromInteger (a * b)
  prop "pscale/pscalar mult" $ \s (P a) -> pscale s a === pscalar s * a

substSpec :: Spec
substSpec = describe "psubst" $
  prop "psubst pvar == id" $
    \(P a) -> psubst pvar a === a

foldSpec :: Spec
foldSpec = describe "pfold" $ do
  prop "ringFold pscalar pvar == identity" $ \(P a) -> pfold (ringFold pscalar pvar) a === a
  prop "ringFold evaluate" $ \(P a) (Blind f) -> pevaluate (\v p -> f v ^ p) a === pfold (ringFold id f) a

showSpec :: Spec
showSpec = describe "show" $ forM_ showExamples $ \(val, str) -> it str $ show val `shouldBe` str

showExamples :: [(Polynomial Int Var, String)]
showExamples =
  [ (0, "0"),
    (1, "1"),
    (1 - x, "1 - x"),
    (-(x - y) ^ (3 :: Int), "-3 x y² + 3 x² y - x³ + y³")
  ]
  where
    x = pvar X
    y = pvar Y
