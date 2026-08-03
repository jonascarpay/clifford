{-# LANGUAGE DerivingStrategies #-}

-- | Utilities for working with symbolic multivectors, i.e. multivectors of polynomials.
module Clifford.SymbolicMultivector
  ( SymbolicMultivector,
    StringVar (..),
    svar,
    generic,
    -- forGrades,
    -- forGrade,
    -- forBlades,
    subscripts,
    Subscripted (..),
  )
where

import Clifford.Multivector (Multivector, generateM, mkScalar)
import Clifford.Polynomial (Polynomial, pvar)
import Clifford.Signature (KnownSignature)
import Clifford.Util (toSub)
import Control.Monad (liftM2)
import Data.String (IsString (..))

-- | A symbolic multivector is a multivector over a free commutative ring, i.e. a polynomial.
type SymbolicMultivector σs var = Multivector σs (Polynomial Int var)

-- | A wrapper around string that hides the quotation marks in its Show instance.
newtype StringVar = StringVar String
  deriving newtype (Eq, Ord)

instance Show StringVar where
  show (StringVar str) = str

instance IsString StringVar where
  fromString = StringVar

-- | A variable consisting of a string and an index.
--
-- > print $ Subscript "a" 1
-- a₁
data Subscripted = Subscript String Int
  deriving stock (Eq, Ord)

instance Show Subscripted where
  show (Subscript sym n) = sym <> fmap toSub (show n)

subscripts :: String -> [Subscripted]
subscripts sym = Subscript sym <$> [1 ..]

svar :: (KnownSignature σs, Ord var) => var -> SymbolicMultivector σs var
svar = mkScalar . pvar

newtype Fresh a = Fresh (Int -> (Int, a))
  deriving stock (Functor)

runFresh :: Fresh a -> a
runFresh (Fresh m) = snd $ m 0

fresh :: Fresh Int
fresh = Fresh (\n -> seq n (n + 1, n))

instance Applicative Fresh where
  pure a = Fresh $ \n -> (n, a)
  liftA2 = liftM2

instance Monad Fresh where
  Fresh a >>= f = Fresh $ \n ->
    let (n', b) = a n
        Fresh f' = f b
     in f' n'

generic :: (KnownSignature σs, Ord var) => ([Int] -> Bool) -> (Int -> var) -> SymbolicMultivector σs var
generic p var = runFresh $ generateM $ \blades -> if p blades then pvar . var <$> fresh else pure 0
