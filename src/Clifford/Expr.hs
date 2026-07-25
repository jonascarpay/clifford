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

data Expr a
  = Lit Integer -- non-negatve
  | Var a
  | Neg (Expr a)
  | Sum [Expr a] -- at least 2 elements
  | Prod [Expr a] -- at least 2 elements
  | Pow (Expr a) Int -- non-negative exponent
  deriving stock (Eq, Show, Functor, Foldable, Traversable)

instance Applicative Expr where
  pure = Var
  liftA2 = liftM2

instance Monad Expr where
  a >>= f = case a of
    Lit n -> Lit n
    Var a -> f a
    Neg a -> eneg (a >>= f)
    Sum a -> esum ((>>= f) <$> a)
    Prod a -> eprod ((>>= f) <$> a)
    Pow a e -> epow (a >>= f) e

instance Num (Expr a) where
  a + b = esum [a, b]
  a * b = eprod [a, b]
  fromInteger = elit
  negate = eneg
  abs = error "not implemented"
  signum = error "not implemented"

elit :: Integer -> Expr a
elit n
  | n < 0 = Neg (Lit (negate n))
  | otherwise = (Lit n)

evar :: a -> Expr a
evar = pure

eneg :: Expr a -> Expr a
eneg (Neg e) = e
eneg (Lit 0) = Lit 0
eneg (Sum es) = esum (eneg <$> es)
eneg e = (Neg e)

esum :: [Expr a] -> Expr a
esum es = collapse $ case foldr step (0, []) es of
  (0, es) -> es
  (n, es) -> elit n : es
  where
    step :: Expr a -> (Integer, [Expr a]) -> (Integer, [Expr a])
    step (Lit n) (sum, tail) = (sum + n, tail)
    step (Neg (Lit n)) (sum, tail) = (sum - n, tail)
    step (Sum es) acc = foldr step acc es
    step e (sum, acc) = (sum, e : acc)
    collapse :: [Expr a] -> Expr a
    collapse [] = Lit 0
    collapse [e] = e
    collapse es = Sum es

eprod :: [Expr a] -> Expr a
eprod es = case foldr step (1, []) es of
  (0, _) -> Lit 0
  (1, t) -> collapse t
  (-1, t) -> eneg $ collapse t
  (n, t)
    | n > 0 -> collapse (elit n : t)
    | otherwise -> eneg $ collapse (elit (negate n) : t)
  where
    step :: Expr a -> (Integer, [Expr a]) -> (Integer, [Expr a])
    step (Neg e) (s, t) = step e (negate s, t)
    step (Lit n) (fact, tail) = (n * fact, tail)
    step (Prod es) acc = foldr step acc es
    step e (s, t) = (s, e : t)
    collapse :: [Expr a] -> Expr a
    collapse [] = Lit 1
    collapse [e] = e
    collapse es = Prod es

epow :: Expr a -> Int -> Expr a
epow _ n | n < 0 = error "epos: negative exponent"
epow _ 0 = 1
epow (Lit n) m = elit (n ^ m)
epow e 1 = e
epow (Pow e n) m = epow e (n * m)
epow (Neg e) n = let e' = epow e n in if even n then e' else eneg e'
epow e n = Pow e n

eevaluate :: (Num a) => Expr a -> a
eevaluate (Var a) = a
eevaluate (Lit n) = fromIntegral n
eevaluate (Neg e) = negate $ eevaluate e
eevaluate (Sum es) = sum (eevaluate <$> es)
eevaluate (Prod es) = product (eevaluate <$> es)
eevaluate (Pow e n) = eevaluate e ^ n
