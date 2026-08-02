{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}

module Clifford.Polynomial
  ( Polynomial,
    pvar,
    pevaluate,
    plist,
    plookup,
    pscalar,
    pscale,
    psubst,
    pfold,
  )
where

import Clifford.Notation (Notation (..), foldTerms, unicodeMath)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.String (IsString (..))

-- A (potentially empty) product of non-negative powers of variables, e.g. x^2 y^5
type Monomial var = Map var Int

-- | A multivariate polynomial, with coefficients of type `coeff` and variables of type `var`.
--
-- Polynomials are useful to us as a way to represent simple arithmetic expressions involving scalars, variables, addition, negation, subtraction, and multiplication.
-- More technically, multivectors are usually defined over commutative rings, and polynomials are _free_ commutative rings.
--
-- `var` is in the last position to support Monad-flavored variable lifting and substitution, with @pvar@ and @psubst@, respectively.
--
-- > let x = pvar 'x'
-- > (1 - 3 * x) ^ 2
-- 1 - 6 'x' + 9 'x'²
newtype Polynomial coeff var = UnsafeMkPoly (Map (Monomial var) coeff)
  deriving stock (Eq)

-- | Ordered by the sign of the lowest-order term of the difference.
-- The laws are checked in @PolynomialSpec@.
instance (Num coeff, Ord var, Ord coeff) => Ord (Polynomial coeff var) where
  compare (UnsafeMkPoly a) (UnsafeMkPoly b) = go $ Map.toAscList $ Map.unionWith (+) a (negate <$> b)
    where
      go [] = EQ
      go ((_, 0) : cs) = go cs
      go ((_, c) : _) = compare c 0

mkPoly :: (Eq coeff, Num coeff) => Map (Monomial var) coeff -> Polynomial coeff var
mkPoly = UnsafeMkPoly . Map.filter (/= 0)

-- | Lift a coefficient into a polynomial.
pscalar :: (Num coeff, Eq coeff, Ord var) => coeff -> Polynomial coeff var
pscalar = mkPoly . Map.singleton mempty

-- | Scale a polynomial by some constant.
pscale :: (Eq coeff, Num coeff) => coeff -> Polynomial coeff var -> Polynomial coeff var
pscale s (UnsafeMkPoly p) = mkPoly $ fmap (* s) p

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

plookup :: (Num coeff, Ord var) => [(var, Int)] -> Polynomial coeff var -> coeff
plookup vs (UnsafeMkPoly p) = fromMaybe 0 $ Map.lookup (Map.fromListWith (+) vs) p

instance (Num coeff, IsString var) => IsString (Polynomial coeff var) where
  fromString = pvar . fromString

instance (Eq coeff, Ord var, Num coeff) => Num (Polynomial coeff var) where
  UnsafeMkPoly a + UnsafeMkPoly b = mkPoly (Map.unionWith (+) a b)
  UnsafeMkPoly a * UnsafeMkPoly b = mkPoly $ Map.fromListWith (+) $ do
    (pp1, c1) <- Map.toList a
    (pp2, c2) <- Map.toList b
    return (Map.unionWith (+) pp1 pp2, c1 * c2)
  negate (UnsafeMkPoly p) = UnsafeMkPoly (negate <$> p)
  fromInteger = pscalar . fromInteger
  abs = error "not implemented"
  signum = error "not implemented"

instance (Show var, Ord coeff, Num coeff, Show coeff) => Show (Polynomial coeff var) where
  showsPrec d p = pfold (unicodeMath (flip showsPrec)) p d

-- | Left-fold a polynomial using the specified notation.
pfold :: forall coeff var a. Notation coeff var a -> Polynomial coeff var -> a
pfold n@(Notation {..}) poly = foldTerms n positiveTerm (plist poly)
  where
    positiveTerm :: coeff -> [(var, Int)] -> a
    positiveTerm c ((v, p) : vs) | isUnit c = vars (var v p) vs
    positiveTerm c vs = vars (coeff c) vs

    vars :: a -> [(var, Int)] -> a
    vars acc [] = acc
    vars acc ((v, p) : vs) = vars (acc `lmul` var v p) vs
