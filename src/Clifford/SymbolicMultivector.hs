{-# LANGUAGE DerivingStrategies #-}

-- | Utilities for working with symbolic multivectors, i.e. multivectors of polynomials.
module Clifford.SymbolicMultivector
  ( SymbolicMultivector,
    StringVar (..),
    forGrades,
    forGrade,
    forBlades,
    subscripts,
    Subscripted (..),
  )
where

import Clifford.Multivector (Multivector, bladeMap, gradeMap)
import Clifford.Polynomial (Polynomial, pvar)
import Clifford.Signature (KnownSignature)
import Clifford.Util (toSub)
import Data.String (IsString (..))
import Data.Traversable (mapAccumL)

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

generate :: (Ord var) => [var] -> Multivector σs Bool -> SymbolicMultivector σs var
generate vars shape = snd $ mapAccumL f vars shape
  where
    f [] True = error "generate: Not enough variables"
    f (v : vs) True = (vs, pvar v)
    f vs False = (vs, 0)

-- Should we just make these return `Subscripted`?
forGrades ::
  (Ord var, KnownSignature σs) =>
  [var] ->
  (Int -> Bool) ->
  SymbolicMultivector σs var
forGrades vars p = generate vars $ gradeMap (\grade () -> p grade) (pure ())

forGrade ::
  (Ord var, KnownSignature σs) =>
  [var] ->
  Int ->
  SymbolicMultivector σs var
forGrade vars p = generate vars $ gradeMap (\grade () -> p == grade) (pure ())

forBlades ::
  (Ord var, KnownSignature σs) =>
  ([Int] -> Bool) ->
  [var] ->
  SymbolicMultivector σs var
forBlades p ns = generate ns $ bladeMap (\blades () -> p blades) (pure ())
