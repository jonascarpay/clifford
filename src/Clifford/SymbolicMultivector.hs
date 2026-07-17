module Clifford.SymbolicMultivector
  ( SymbolicMultivector,
    prettyPrint,
    printSmv,
    forGrades,
    forBlades,
  )
where

import Clifford.Multivector (Multivector, bladeMap, gradeMap, toBasisList)
import Clifford.Polynomial (Polynomial, plist, pvar)
import Clifford.Signature (KnownSignature)
import Clifford.Util (toSub, toSuper)
import Data.Traversable (mapAccumL)

type SymbolicTerm namespace = Polynomial (namespace, Int) Int

type SymbolicMultivector namespace σs = Multivector σs (SymbolicTerm namespace)

generate :: (Ord namespace) => namespace -> Multivector σs Bool -> SymbolicMultivector namespace σs
generate ns shape = snd $ mapAccumL (\n b -> if b then (succ n, pvar (ns, n)) else (n, 0)) 0 shape

forGrades ::
  (Ord namespace, KnownSignature σs) =>
  namespace ->
  (Int -> Bool) ->
  SymbolicMultivector namespace σs
forGrades ns p = generate ns $ gradeMap (\grade () -> p grade) (pure ())

forBlades ::
  (Ord namespace, KnownSignature σs) =>
  ([Int] -> Bool) ->
  namespace ->
  SymbolicMultivector namespace σs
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

showPoly :: (Show namespace) => Bool -> SymbolicTerm namespace -> String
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

showMonomial :: (Show namespace) => (Int, [((namespace, Int), Int)]) -> String
showMonomial (coeff, []) = show coeff
showMonomial (1, vars) = unwords (fmap showVar vars)
showMonomial (-1, vars) = "-" <> unwords (fmap showVar vars)
showMonomial (coeff, vars) = unwords (show coeff : fmap showVar vars)

showVar :: (Show namespace) => ((namespace, Int), Int) -> String
showVar (v, 1) = showVarName v
showVar (v, p) = showVarName v <> fmap toSuper (show p)

showVarName :: (Show namespace) => (namespace, Int) -> String
showVarName (ns, i) = show ns <> fmap toSub (show i)
