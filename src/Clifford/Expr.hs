{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}

module Clifford.Expr
  ( Expr (..),
    escalar,
    escale,
    esum,
    eprod,
    epow,
    evar,
    eevaluate,
  )
where

import Control.Monad (liftM2)
import Data.String (IsString (..))

-- | An arithmetic expression over a ring @s@, with variables in @a@, to be rendered or pretty-printed.
--
-- This should never be constructed manually, instead using the smart constructors exported by this module, or through `Num`/`Monad`.
-- The smart constructor guarantuees are documented below.
--
-- Makes a distinction between scaling and multiplication, and during normalization turns multiplication into scaling whenever possible.
-- This makes it possible to generate code for vector spaces that are not rings.
--
-- Does normalization assuming the normal ring axioms, and that scalar multiplication is commutative.
data Expr s a
  = Scalar s
  | Var a
  | -- | s is not 0 or 1, inner expression is not a scale or scalar.
    Scale s (Expr s a)
  | -- | at least 2 elements, no sums, at most one scalar and only in head position
    Sum [Expr s a]
  | -- | at least 2 elements, no products, scalars, or scales. Any scalars in a product float up to a single `Scale` of the entire product.
    Prod [Expr s a]
  | -- | exponent at least 2, base is not a scalar, scale, or power
    Pow (Expr s a) Int
  deriving stock (Eq, Show, Functor, Foldable, Traversable)

instance (Eq s, Num s) => Applicative (Expr s) where
  pure = Var
  liftA2 = liftM2

instance (Eq s, Num s) => Monad (Expr s) where
  a >>= f = case a of
    Scalar s -> Scalar s
    Var a -> f a
    Scale s e -> escale s (e >>= f)
    Sum a -> esum ((>>= f) <$> a)
    Prod a -> eprod ((>>= f) <$> a)
    Pow a e -> epow (a >>= f) e

instance (Eq s, Num s) => Num (Expr s a) where
  a + b = esum [a, b]
  a * b = eprod [a, b]
  fromInteger = escalar . fromInteger
  negate = escale (-1)
  abs = error "not implemented"
  signum = error "not implemented"

instance (IsString a) => IsString (Expr s a) where
  fromString = Var . fromString

escalar :: s -> Expr s a
escalar = Scalar

evar :: a -> Expr s a
evar = Var

escale :: (Eq s, Num s) => s -> Expr s a -> Expr s a
escale 1 e = e
escale 0 _ = Scalar 0
escale s (Scale s' e) = escale (s * s') e
escale s (Scalar s') = escalar (s * s')
escale s e = Scale s e

esum :: (Eq s, Num s) => [Expr s a] -> Expr s a
esum es = collapse $ case foldr step (0, []) es of
  (0, es) -> es
  (n, es) -> escalar n : es
  where
    step :: (Num s) => Expr s a -> (s, [Expr s a]) -> (s, [Expr s a])
    step (Scalar n) (sum, tail) = (sum + n, tail)
    step (Sum es) acc = foldr step acc es
    step e (sum, acc) = (sum, e : acc)
    collapse :: (Num s) => [Expr s a] -> Expr s a
    collapse [] = Scalar 0
    collapse [e] = e
    collapse es = Sum es

eprod :: (Eq s, Num s) => [Expr s a] -> Expr s a
eprod es = let (s, t) = foldr step (1, []) es in escale s $ collapse t
  where
    step :: (Num s) => Expr s a -> (s, [Expr s a]) -> (s, [Expr s a])
    step (Scale s' e) (s, t) = step e (s' * s, t)
    step (Scalar s') (s, tail) = (s' * s, tail)
    step (Prod es) acc = foldr step acc es
    step e (s, t) = (s, e : t)
    collapse :: (Num s) => [Expr s a] -> Expr s a
    collapse [] = Scalar 1
    collapse [e] = e
    collapse es = Prod es

epow :: (Eq s, Num s) => Expr s a -> Int -> Expr s a
epow _ n | n < 0 = error "epow: negative exponent"
epow _ 0 = 1
epow (Scalar n) m = escalar (n ^ m)
epow e 1 = e
epow (Pow e n) m = epow e (n * m)
epow (Scale s e) m = escale (s ^ m) (epow e m)
epow e n = Pow e n

eevaluate :: (Num s) => (a -> s) -> Expr s a -> s
eevaluate env = go
  where
    go (Var a) = env a
    go (Scalar s) = s
    go (Scale s e) = s * go e
    go (Sum es) = sum (go <$> es)
    go (Prod es) = product (go <$> es)
    go (Pow e n) = go e ^ n
