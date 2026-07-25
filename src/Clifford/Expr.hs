{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}

module Clifford.Expr
  ( Expr (..),
    elit,
    eneg,
    esum,
    eprod,
    epow,
    evar,
    eevaluate,
  )
where

import Control.Monad (liftM2)

-- | An arithmetic expression over an ordered ring, to be rendered or pretty-printed.
-- Does normalization assuming the normal ring axioms, and that scalar multiplication is commutative.
-- This should never be constructed manually, instead using the smart constructors exported by this module.
data Expr s a
  = Scalar s -- non-negatve
  | Var a
  | Neg (Expr s a)
  | Sum [Expr s a] -- at least 2 elements
  | Prod [Expr s a] -- at least 2 elements
  | Pow (Expr s a) Int -- non-negative exponent
  deriving stock (Eq, Show, Functor, Foldable, Traversable)

instance (Ord s, Num s) => Applicative (Expr s) where
  pure = Var
  liftA2 = liftM2

instance (Ord s, Num s) => Monad (Expr s) where
  a >>= f = case a of
    Scalar s -> Scalar s
    Var a -> f a
    Neg a -> eneg (a >>= f)
    Sum a -> esum ((>>= f) <$> a)
    Prod a -> eprod ((>>= f) <$> a)
    Pow a e -> epow (a >>= f) e

instance (Ord s, Num s) => Num (Expr s a) where
  a + b = esum [a, b]
  a * b = eprod [a, b]
  fromInteger = elit . fromInteger
  negate = eneg
  abs = error "not implemented"
  signum = error "not implemented"

elit :: (Ord s, Num s) => s -> Expr s a
elit n
  | n < 0 = Neg (Scalar (negate n))
  | otherwise = (Scalar n)

evar :: (Ord s, Num s) => a -> Expr s a
evar = pure

eneg :: (Ord s, Num s) => Expr s a -> Expr s a
eneg (Neg e) = e
eneg (Scalar 0) = Scalar 0
eneg (Sum es) = esum (eneg <$> es)
eneg e = (Neg e)

esum :: (Ord s, Num s) => [Expr s a] -> Expr s a
esum es = collapse $ case foldr step (0, []) es of
  (0, es) -> es
  (n, es) -> elit n : es
  where
    step :: (Num s) => Expr s a -> (s, [Expr s a]) -> (s, [Expr s a])
    step (Scalar n) (sum, tail) = (sum + n, tail)
    step (Neg (Scalar n)) (sum, tail) = (sum - n, tail)
    step (Sum es) acc = foldr step acc es
    step e (sum, acc) = (sum, e : acc)
    collapse :: (Num s) => [Expr s a] -> Expr s a
    collapse [] = Scalar 0
    collapse [e] = e
    collapse es = Sum es

eprod :: (Ord s, Num s) => [Expr s a] -> Expr s a
eprod es = case foldr step (1, []) es of
  (0, _) -> Scalar 0
  (1, t) -> collapse t
  (-1, t) -> eneg $ collapse t
  (n, t)
    | n > 0 -> collapse (elit n : t)
    | otherwise -> eneg $ collapse (elit (negate n) : t)
  where
    step :: (Num s) => Expr s a -> (s, [Expr s a]) -> (s, [Expr s a])
    step (Neg e) (s, t) = step e (negate s, t)
    step (Scalar n) (fact, tail) = (n * fact, tail)
    step (Prod es) acc = foldr step acc es
    step e (s, t) = (s, e : t)
    collapse :: (Num s) => [Expr s a] -> Expr s a
    collapse [] = Scalar 1
    collapse [e] = e
    collapse es = Prod es

epow :: (Ord s, Num s) => Expr s a -> Int -> Expr s a
epow _ n | n < 0 = error "epos: negative exponent"
epow _ 0 = 1
epow (Scalar n) m = elit (n ^ m)
epow e 1 = e
epow (Pow e n) m = epow e (n * m)
epow (Neg e) n = let e' = epow e n in if even n then e' else eneg e'
epow e n = Pow e n

eevaluate :: (Num s) => (a -> s) -> Expr s a -> s
eevaluate env = go
  where
    go (Var a) = env a
    go (Scalar s) = s
    go (Neg e) = negate $ go e
    go (Sum es) = sum (go <$> es)
    go (Prod es) = product (go <$> es)
    go (Pow e n) = go e ^ n
