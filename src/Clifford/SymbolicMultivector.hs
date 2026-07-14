module Clifford.SymbolicMultivector
  ( SymbolicMultivector,
    prettyPrint,
    printSmv,
  )
where

import Clifford.Multivector (Multivector, toBasisList)
import Clifford.Polynomial (Polynomial, plist)
import Clifford.Util (toSub, toSuper)

type SymbolicTerm = Polynomial String Int

type SymbolicMultivector σs = Multivector σs SymbolicTerm

printSmv :: SymbolicMultivector σs -> IO ()
printSmv = putStrLn . prettyPrint

-- | Render a symbolic multivector, e.g. @(3 a + 2 b²) e₀₁ - c e₃@.
prettyPrint :: SymbolicMultivector σs -> String
prettyPrint mv = case toBasisList mv of
  [] -> "0"
  terms -> joinSum (fmap showTerm terms)

showTerm :: (SymbolicTerm, [Int]) -> String
showTerm (poly, []) = showPoly False poly
showTerm (poly, indices) = case plist poly of
  [(1, [])] -> basis
  [(-1, [])] -> "-" <> basis
  _ -> showPoly True poly <> " " <> basis
  where
    basis = "e" <> concatMap (fmap toSub . show) indices

showPoly :: Bool -> SymbolicTerm -> String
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

showMonomial :: (Int, [(String, Int)]) -> String
showMonomial (coeff, []) = show coeff
showMonomial (1, vars) = unwords (fmap showVar vars)
showMonomial (-1, vars) = "-" <> unwords (fmap showVar vars)
showMonomial (coeff, vars) = unwords (show coeff : fmap showVar vars)

showVar :: (String, Int) -> String
showVar (v, 1) = v
showVar (v, p) = v <> fmap toSuper (show p)
