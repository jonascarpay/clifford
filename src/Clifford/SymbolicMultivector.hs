{-# LANGUAGE DerivingStrategies #-}

module Clifford.SymbolicMultivector
  ( SymbolicMultivector,
    prettyPrint,
    printSmv,
    forGrades,
    forGrade,
    forBlades,
    subscripted,
    Subscripted (..),
  )
where

import Clifford.Multivector (Multivector, bladeMap, gradeMap, toBasisList)
import Clifford.Polynomial (Polynomial, plist, pvar)
import Clifford.Signature (KnownSignature)
import Clifford.Util (toSub, toSuper)
import Data.Traversable (mapAccumL)

type SymbolicTerm var = Polynomial var Int

type SymbolicMultivector var σs = Multivector σs (SymbolicTerm var)

data Subscripted = Subscripted String Int
  deriving stock (Eq, Ord)

instance Show Subscripted where
  show (Subscripted sym n) = sym <> fmap toSub (show n)

subscripted :: String -> [Subscripted]
subscripted sym = [Subscripted sym ix | ix <- [1 ..]]

generate :: (Ord var) => [var] -> Multivector σs Bool -> SymbolicMultivector var σs
generate vars shape = snd $ mapAccumL f vars shape
  where
    f [] True = error "generate: Not enough variables"
    f (v : vs) True = (vs, pvar v)
    f vs False = (vs, 0)

forGrades ::
  (Ord var, KnownSignature σs) =>
  [var] ->
  (Int -> Bool) ->
  SymbolicMultivector var σs
forGrades vars p = generate vars $ gradeMap (\grade () -> p grade) (pure ())

forGrade ::
  (Ord var, KnownSignature σs) =>
  [var] ->
  Int ->
  SymbolicMultivector var σs
forGrade vars p = generate vars $ gradeMap (\grade () -> p == grade) (pure ())

forBlades ::
  (Ord var, KnownSignature σs) =>
  ([Int] -> Bool) ->
  [var] ->
  SymbolicMultivector var σs
forBlades p ns = generate ns $ bladeMap (\blades () -> p blades) (pure ())

printSmv :: (Ord namespace, Show namespace) => SymbolicMultivector namespace σs -> IO ()
printSmv = putStrLn . prettyPrint

-- | Render a symbolic multivector, e.g. @(3 a + 2 b²) e₀₁ - c e₃@.
prettyPrint :: (Ord namespace, Show namespace) => SymbolicMultivector namespace σs -> String
prettyPrint mv = case toBasisList mv of
  [] -> "0"
  terms -> joinSum (fmap showTerm terms)

showTerm :: (Show namespace) => (SymbolicTerm namespace, [Int]) -> String
showTerm (poly, []) = showPoly False poly
showTerm (poly, indices) = case plist poly of
  [(1, [])] -> basis
  [(-1, [])] -> "-" <> basis
  _ -> showPoly True poly <> " " <> basis
  where
    basis = "e" <> concatMap (fmap toSub . show) indices

showPoly :: (Show var) => Bool -> SymbolicTerm var -> String
showPoly inProduct poly = case plist poly of
  [] -> "0"
  [m] -> showMonomial m
  ms -> parensIf inProduct (joinSum (fmap showMonomial ms))

parensIf :: Bool -> String -> String
parensIf True s = "(" <> s <> ")"
parensIf False s = s

joinSum :: [String] -> String
joinSum [] = "0"
joinSum (t : ts) = t <> concatMap step ts
  where
    step ('-' : rest) = " - " <> rest
    step s = " + " <> s

showMonomial :: (Show var) => (Int, [(var, Int)]) -> String
showMonomial (coeff, []) = show coeff
showMonomial (1, vars) = unwords (fmap showVar vars)
showMonomial (-1, vars) = "-" <> unwords (fmap showVar vars)
showMonomial (coeff, vars) = unwords (show coeff : fmap showVar vars)

showVar :: (Show var) => (var, Int) -> String
showVar (v, 1) = show v
showVar (v, p) = show v <> fmap toSuper (show p)
