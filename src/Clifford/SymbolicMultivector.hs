module Clifford.SymbolicMultivector
  ( SymbolicMultivector,
    prettyPrint,
    printSmv,
  )
where

import Clifford.Multivector (Multivector, toBasisList)
import Clifford.Polynomial (Polynomial, plist)

type SymbolicTerm = Polynomial String Int

type SymbolicMultivector σs = Multivector σs SymbolicTerm

printSmv :: SymbolicMultivector σs -> IO ()
printSmv = putStrLn . prettyPrint

-- | Render a symbolic multivector, e.g. @(3 a + 2 b²) e₀₁ - c e₃@.
prettyPrint :: SymbolicMultivector σs -> String
prettyPrint mv = case toBasisList mv of
  [] -> "0"
  terms -> joinSum (fmap showTerm terms)

-- A single graded term: its polynomial coefficient followed by the basis
-- vectors. Coefficients of ±1 collapse to just their sign.
showTerm :: (SymbolicTerm, [Int]) -> String
showTerm (poly, []) = showPoly False poly
showTerm (poly, indices) = case plist poly of
  [(1, [])] -> basis
  [(-1, [])] -> "-" <> basis
  _ -> showPoly True poly <> " " <> basis
  where
    basis = "e" <> concatMap (fmap toSub . show) indices

-- Only wrap in parentheses when a genuine sum sits in a product context.
showPoly :: Bool -> SymbolicTerm -> String
showPoly inProduct poly = case plist poly of
  [] -> "0"
  [m] -> showMonomial m
  ms -> parensIf inProduct (joinSum (fmap showMonomial ms))

parensIf :: Bool -> String -> String
parensIf True s = "(" <> s <> ")"
parensIf False s = s

-- Join summands with @+@, turning a leading @-@ on the next summand into a
-- subtraction so we never print @a + -b@.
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

toSuper :: Char -> Char
toSuper '0' = '⁰'
toSuper '1' = '¹'
toSuper '2' = '²'
toSuper '3' = '³'
toSuper '4' = '⁴'
toSuper '5' = '⁵'
toSuper '6' = '⁶'
toSuper '7' = '⁷'
toSuper '8' = '⁸'
toSuper '9' = '⁹'
toSuper c = c

toSub :: Char -> Char
toSub '0' = '₀'
toSub '1' = '₁'
toSub '2' = '₂'
toSub '3' = '₃'
toSub '4' = '₄'
toSub '5' = '₅'
toSub '6' = '₆'
toSub '7' = '₇'
toSub '8' = '₈'
toSub '9' = '₉'
toSub c = c
