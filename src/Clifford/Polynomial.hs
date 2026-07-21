{-# LANGUAGE DerivingStrategies #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}

module Clifford.Polynomial
  ( Polynomial,
    pvar,
    pevaluate,
    plist,
    pscale,
    psubst,
  )
where

import Clifford.Util (joinS, toSuper)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.String (IsString (..))

-- A (potentially empty) product of non-negative powers of variables, e.g. x^2 y^5
type Monomial var = Map var Int

-- | A multivariate polynomial, with coefficients of type `coeff` and variables of type `var`.
-- `var` is in the last position to support Monad-flavored variable lifting and substitution.
-- Polynomials are free commutative rings.
-- We use them to represent algebraic expressions involving addition, multiplication, integers, and variables.
--
-- > let x = pvar 'x'
-- > (1 - 3 * x) ^ 2
-- 1 + (-6) 'x' + 9 'x'²
newtype Polynomial coeff var = UnsafeMkPoly {unPoly :: Map (Monomial var) coeff}
  deriving stock (Eq)

mkPoly :: (Eq coeff, Num coeff) => Map (Monomial var) coeff -> Polynomial coeff var
mkPoly = UnsafeMkPoly . Map.filter (/= 0)

-- | Scale a polynomial by some constant.
pscale :: (Eq coeff, Num coeff) => coeff -> Polynomial coeff var -> Polynomial coeff var
pscale s = mkPoly . fmap (* s) . unPoly

-- | Lift a variable into a polynomial.
pvar :: (Num coeff) => var -> Polynomial coeff var
pvar v = UnsafeMkPoly $ Map.singleton (Map.singleton v 1) 1

-- | Monad-style variable substitution.
psubst :: (Ord var', Num coeff, Eq coeff) => (var -> Polynomial coeff var') -> Polynomial coeff var -> Polynomial coeff var'
psubst f (UnsafeMkPoly a) =
  sum
    [ pscale coeff $ product [f v ^ pow | (v, pow) <- Map.toList mono]
    | (mono, coeff) <- Map.toList a
    ]

-- | Evaluate a polynomial.
pevaluate :: forall var coeff. (Num coeff) => (var -> Int -> coeff) -> Polynomial coeff var -> coeff
pevaluate fExp (UnsafeMkPoly a) = sum . fmap (\(pp, c) -> evalPP pp * c) $ Map.toList a
  where
    evalPP :: Monomial var -> coeff
    evalPP pp = product . fmap (uncurry fExp) $ Map.toList pp

-- | Turn the polynomial into a sum-of-products list.
plist :: Polynomial coeff var -> [(coeff, [(var, Int)])]
plist (UnsafeMkPoly a) = (\(pp, coeff) -> (coeff, Map.toList pp)) <$> Map.toList a

instance (Num coeff, IsString var) => IsString (Polynomial coeff var) where
  fromString = pvar . fromString

instance (Eq coeff, Ord var, Num coeff) => Num (Polynomial coeff var) where
  UnsafeMkPoly a + UnsafeMkPoly b = mkPoly (Map.unionWith (+) a b)
  UnsafeMkPoly a * UnsafeMkPoly b = mkPoly $ Map.fromListWith (+) $ do
    (pp1, c1) <- Map.toList a
    (pp2, c2) <- Map.toList b
    return (Map.unionWith (+) pp1 pp2, c1 * c2)
  negate = UnsafeMkPoly . fmap negate . unPoly
  fromInteger = mkPoly . Map.singleton mempty . fromInteger
  abs = error "not implemented"
  signum = error "not implemented"

instance (Show var, Eq coeff, Num coeff, Show coeff) => Show (Polynomial coeff var) where
  showsPrec d (UnsafeMkPoly terms) = case Map.toList terms of
    [] -> showString "0"
    [term] -> showTerm d term
    ts -> showParen (d > 6) $ joinS (showString " + ") (showTerm 7 <$> ts)
    where
      showTerm :: Int -> (Monomial var, coeff) -> ShowS
      showTerm d (vars, 1) = showsMono d vars
      showTerm d (vars, coeff)
        | Map.null vars = showsPrec d coeff
        | otherwise = showParen (d > 7) $ showsPrec 7 coeff . showChar ' ' . showsMono 7 vars

      showsMono :: Int -> Monomial var -> ShowS
      showsMono d vars = case Map.toList vars of
        [] -> showString "1"
        [factor] -> showFactor d factor
        factors -> showParen (d > 7) $ joinS (showChar ' ') (showFactor 8 <$> factors)

      showFactor :: Int -> (var, Int) -> ShowS
      showFactor d (var, 1) = showsPrec d var
      showFactor d (var, pow) = showParen (d > 8) $ showsPrec 9 var . showString (toSuper <$> show pow)
