{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}

module Main (main) where

import Clifford.Multivector
import Clifford.Notation (Notation (..))
import Clifford.Polynomial (Polynomial, pfold)
import Clifford.Signature
import Clifford.SymbolicMultivector
import Control.Monad
import Data.List (intercalate)

data Var = Var Int String
  deriving stock (Eq, Ord)

instance Show Var where
  show (Var n str) = "a" <> show n <> "." <> str

data Struct a = Struct
  { name :: String,
    fields :: [(String, a)]
  }

type BStruct σs = Struct (Vec σs)

type RStruct = Struct (Polynomial Int Var)

type Vec σs = SymbolicMultivector σs Var

[w, x, y] = basisVectors :: [Vec PGA2D]

scalar, line, point, pscalar, motor :: Struct (Vec PGA2D)
scalar = Struct "Scalar" [("s", 1)]
line = Struct "Line" [("w", w), ("x", x), ("y", y)]
point = Struct "Point" [("wx", w * x), ("wy", w * y), ("xy", x * y)]
pscalar = Struct "PScalar" [("wxy", w * x * y)]
motor = Struct "Motor" [("s", 1), ("wx", w * x), ("wy", w * y), ("xy", x * y)]

grades = [scalar, line, point, pscalar]

unstruct :: Vec σs -> [Struct (Vec σs)] -> [Struct (Polynomial Int Var)]
unstruct src dsts = do
  dst <- dsts
  let l = ((fmap . fmap) (cdot src) dst.fields)
  guard (any ((/= 0) . snd) l)
  pure $ dst {fields = l}

project :: Vec σs -> [Vec σs] -> [Polynomial Int Var]
project v vs = fmap (cdot v) vs

mkVec :: (KnownSignature σs) => Struct (Vec σs) -> Int -> Vec σs
mkVec s ix = sum $ (\(arg, b) -> svar (Var ix arg) * b) <$> s.fields

pairs :: [a] -> [(a, [a])]
pairs [] = []
pairs (a : as) = (a, a : as) : pairs as

renderStruct :: RStruct -> String
renderStruct rs =
  unlines $
    ["  " <> rs.name <> "{"] <> ["    " <> f <> ": " <> renderPoly v <> "," | (f, v) <- rs.fields] <> ["  }"]

renderPoly :: Polynomial Int Var -> String
renderPoly p =
  pfold
    ( Notation
        { zero = showString "T::zero()",
          lplus = \l r -> l . showString ".plus(" . r . showString ")",
          lminus = \l r -> l . showString ".minus(" . r . showString ")",
          lmul = \l r -> l . showString ".mult(" . r . showString ")",
          coeff = \i -> showString $ "T::from_integer(" <> show i <> ")",
          neg = \v -> v . showString ".negated()",
          var = \v p ->
            let v' = shows v
             in case p of
                  1 -> v'
                  2 -> v' . showString ".squared()"
                  _ -> undefined,
          flipNegative = \c -> if c < 0 then Just (negate c) else Nothing,
          isUnit = (== 1)
        }
    )
    p
    ""

renderFn :: String -> [String] -> String -> String -> String
renderFn name args ret body =
  unlines
    [ concat [name, "<T: Ring>(", intercalate ", " (fmap (\(s, n) -> "a" <> show n <> ": " <> s <> "<T>") (zip args [0 :: Int ..])), ") -> ", ret, " {"],
      body,
      "}"
    ]

mkNormsquared :: forall σs. (KnownSignature σs) => [BStruct σs] -> BStruct σs -> String
mkNormsquared grades s =
  unlines
    [ renderFn ("normsquared_" <> s.name) [s.name] resGrad.name (renderStruct resGrad) | resGrad <- unstruct r grades
    ]
  where
    v :: Vec σs
    v = mkVec s 0
    r = gradeProject 0 $ rev v * v

mkWedge :: forall σs. (KnownSignature σs) => [BStruct σs] -> BStruct σs -> BStruct σs -> String
mkWedge grades a b =
  unlines
    [ renderFn ("wedge_" <> a.name <> "_" <> b.name) [a.name, b.name] resGrad.name (renderStruct resGrad) | resGrad <- unstruct r grades
    ]
  where
    r = wedge (mkVec a 0) (mkVec b 1)

mkAntiWedge :: forall σs. (KnownSignature σs) => [BStruct σs] -> BStruct σs -> BStruct σs -> String
mkAntiWedge grades a b =
  unlines
    [ renderFn ("antiwedge_" <> a.name <> "_" <> b.name) [a.name, b.name] resGrad.name (renderStruct resGrad) | resGrad <- unstruct r grades
    ]
  where
    r = regressive (mkVec a 0) (mkVec b 1)

mkInner :: forall σs. (KnownSignature σs) => [BStruct σs] -> BStruct σs -> BStruct σs -> String
mkInner grades a b =
  unlines
    [ renderFn ("lcontr_" <> a.name <> "_" <> b.name) [a.name, b.name] resGrad.name (renderStruct resGrad) | resGrad <- unstruct r grades
    ]
  where
    r = lcontr (mkVec a 0) (mkVec b 1)

main :: IO ()
main = do
  forM_ (pairs grades) $ \(a, bs) -> do
    let va = mkVec a 0
    putStrLn $ "// " <> a.name <> " // " <> show va
    putStrLn $ mkNormsquared grades a
    forM_ bs $ \b -> do
      putStrLn $ "// " <> a.name <> " x " <> b.name
      putStrLn $ mkWedge grades a b
      putStrLn $ mkAntiWedge grades a b
      putStrLn $ mkInner grades a b
