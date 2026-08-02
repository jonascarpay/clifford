{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

module Main (main) where

import Clifford.Multivector
import Clifford.Notation (Notation (..))
import Clifford.Polynomial (Polynomial, pfold)
import Clifford.Signature
import Clifford.SymbolicMultivector
import Control.Monad
import Data.Foldable
import Data.List (intercalate)
import Data.Maybe (isJust, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import System.Environment (getArgs)
import System.Exit (die)

type Lines = [String]

indent :: Lines -> Lines
indent = fmap (\a -> ' ' : ' ' : a)

braced :: String -> Lines -> Lines
braced header body = (header <> " {") : indent body <> ["}"]

data Var = Var Int String
  deriving stock (Eq, Ord)

instance Show Var where
  show (Var n str) = "a" <> show n <> "." <> str

data Struct a = Struct
  { name :: String,
    fields :: [(String, a)]
  }
  deriving stock (Functor, Foldable, Traversable, Eq)

type BStruct σs = Struct (Vec σs)

type RStruct = Struct (Polynomial Int Var)

type Vec σs = SymbolicMultivector σs Var

nullStruct :: Struct σs
nullStruct = Struct "Null" []

projectInto :: forall σs. Vec σs -> [BStruct σs] -> RStruct
projectInto src cands
  | isJust (projectOnto src nullStruct) = error "Vacuous source multivector"
  | otherwise = case mapMaybe (projectOnto src) cands of
      [] -> error $ "No candidate struct represent " <> show src
      c : _ -> c

projectOnto :: forall σs. Vec σs -> BStruct σs -> Maybe (RStruct)
projectOnto src dst = if support src `Set.isSubsetOf` (mconcat $ support <$> toList dst) then Just (cdot src <$> dst) else Nothing
  where
    support :: (Eq a, Num a) => Multivector σs a -> Set [Int]
    support = Set.fromList . fmap snd . toBasisList

mkVec :: (KnownSignature σs) => Struct (Vec σs) -> Int -> Vec σs
mkVec s ix = sum $ (\(arg, b) -> svar (Var ix arg) * b) <$> s.fields

renderStruct :: RStruct -> Lines
renderStruct rs = braced rs.name $ (\(f, v) -> f <> ": " <> renderPoly v <> ",") <$> rs.fields

renderPoly :: Polynomial Int Var -> String
renderPoly poly =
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
    poly
    ""

renderFn :: String -> [String] -> RStruct -> Lines
renderFn name args ret =
  let header = concat ["pub fn ", name, "<T: Ring>(", args', ") -> ", ret.name, "<T>"]
      args' = intercalate ", " (fmap (\(s, n) -> "a" <> show n <> ": " <> s <> "<T>") (zip args [0 :: Int ..]))
   in "#[rustfmt::skip]" : braced header (renderStruct ret)

upcast :: (KnownSignature σs) => BStruct σs -> BStruct σs -> Maybe Lines
upcast from to = renderFn (intercalate "_" ["upcast", from.name, to.name]) [from.name] <$> projectOnto (mkVec from 0) to

unaryOp :: (KnownSignature σs) => String -> (Vec σs -> Vec σs) -> [BStruct σs] -> BStruct σs -> Lines
unaryOp name op rets a =
  renderFn
    (intercalate "_" [name, a.name])
    [a.name]
    (projectInto (op (mkVec a 0)) rets)

binaryOp :: (KnownSignature σs) => String -> (Vec σs -> Vec σs -> Vec σs) -> [BStruct σs] -> BStruct σs -> BStruct σs -> Lines
binaryOp name op rets a b =
  renderFn
    (intercalate "_" [name, a.name, b.name])
    [a.name, b.name]
    (projectInto (op (mkVec a 0) (mkVec b 1)) rets)

renderUpcasts :: (KnownSignature σs) => [BStruct σs] -> IO ()
renderUpcasts structs = do
  putStrLn "//// upcasts ////"
  forM_ [ls | from <- structs, to <- structs, from /= to, Just ls <- [upcast from to]] $ \ls ->
    putStrLn . unlines $ ls

type UnaryOpsTable σs = [(String, Vec σs -> Vec σs, [BStruct σs])]

renderUnaryOps :: (KnownSignature σs) => [BStruct σs] -> UnaryOpsTable σs -> IO ()
renderUnaryOps rets ops = do
  putStrLn "//// unary ops ////"
  forM_ ops $ \(opname, op, args) -> do
    putStrLn $ "// " <> opname <> " //"
    forM_ args $ \arg ->
      putStrLn . unlines $ unaryOp opname op rets arg

type BinaryOpsTable σs = [(String, Vec σs -> Vec σs -> Vec σs, [(BStruct σs, BStruct σs)])]

renderBinaryOps :: (KnownSignature σs) => [BStruct σs] -> BinaryOpsTable σs -> IO ()
renderBinaryOps rets ops = do
  putStrLn "//// binary ops ////"
  forM_ ops $ \(opname, op, args) -> do
    putStrLn $ "// " <> opname <> " //"
    forM_ args $ \(a, b) ->
      putStrLn . unlines $ binaryOp opname op rets a b

pga2d :: IO ()
pga2d = do
  renderUpcasts structs
  renderUnaryOps structs unaryOpsPga2d
  renderBinaryOps structs binaryOpsPga2d
  where
    [w, x, y] = basisVectors :: [Vec PGA2D]

    scalar, line, point, pscalar, motor, flector :: BStruct PGA2D
    scalar = Struct "Scalar" [("s", 1)]
    line = Struct "Line" [("w", w), ("x", x), ("y", y)]
    point = Struct "Point" [("wx", w * x), ("wy", w * y), ("xy", x * y)]
    pscalar = Struct "PScalar" [("wxy", w * x * y)]
    motor = Struct "Motor" (scalar.fields <> point.fields)
    flector = Struct "Flector" (line.fields <> pscalar.fields)

    structs = [scalar, line, point, pscalar, motor, flector]
    ops = [line, point, motor, flector]

    unaryOpsPga2d :: UnaryOpsTable PGA2D
    unaryOpsPga2d =
      [ ("weight_squared_norm", \v -> rev v * v, [scalar, line, point, motor, flector]), -- Null for Pseudoscalar
        ("componentwise_squared_norm", \v -> mkScalar (cdot v v), structs),
        ("bulk_squared_norm", \v -> rev (rcompl v) * (rcompl v), [line, point, motor, flector, pscalar]), -- null for scalar
        ("weight", weight, [scalar, line, point, motor, flector]), -- null for pseudoscalar
        ("bulk", bulk, [line, point, pscalar, motor, flector]), -- null for scalar
        ("reverse", rev, structs),
        ("negate", negate, structs),
        ("dual", rcompl, [line, point]) -- what's the proper metric norm?
      ]

    binaryOpsPga2d :: BinaryOpsTable PGA2D
    binaryOpsPga2d =
      [ ("plus", (+), [(a, a) | a <- structs]),
        ("minus", (-), [(a, a) | a <- structs]),
        ("scale", (*), [(scalar, a) | a <- structs]),
        ("meet", wedge, [(line, line), (line, point), (point, line)]),
        ("join", regressive, [(point, point), (point, line), (line, point)]),
        ("sandwich", \a op -> hat op * a * rev op, (liftA2 (,) ops ops)),
        ("compose", (*), [(a, b) | a <- ops, b <- ops]),
        ("inner", lcontr, [(line, point), (line, line)])
      ]

pga3d :: IO ()
pga3d = do
  renderUpcasts structs
  renderUnaryOps structs unaryOpsPga3d
  renderBinaryOps structs binaryOpsPga3d
  where
    [w, x, y, z] = basisVectors :: [Vec PGA3D]

    scalar, plane, line, point, pscalar, dualScalar, motor, flector :: BStruct PGA3D
    scalar = Struct "Scalar" [("s", 1)]
    plane = Struct "Plane" [("w", w), ("x", x), ("y", y), ("z", z)]
    line = Struct "Line" [("wx", w * x), ("wy", w * y), ("wz", w * z), ("xy", x * y), ("xz", x * z), ("yz", y * z)]
    point = Struct "Point" [("wxy", w * x * y), ("wxz", w * x * z), ("wyz", w * y * z), ("xyz", x * y * z)]
    pscalar = Struct "PScalar" [("wxyz", w * x * y * z)]
    dualScalar = Struct "DualScalar" (scalar.fields <> pscalar.fields)
    motor = Struct "Motor" (scalar.fields <> line.fields <> pscalar.fields)
    flector = Struct "Flector" (plane.fields <> point.fields)

    structs = [scalar, plane, line, point, pscalar, dualScalar, motor, flector]
    ops = [plane, line, point, motor, flector]

    unaryOpsPga3d :: UnaryOpsTable PGA3D
    unaryOpsPga3d =
      [ ("weight_squared_norm", \v -> rev v * v, [scalar, plane, line, point, motor, flector]), -- Null for Pseudoscalar
        ("componentwise_squared_norm", \v -> mkScalar (cdot v v), structs),
        ("bulk_squared_norm", \v -> rev (rcompl v) * rcompl v, [plane, line, point, pscalar, motor, flector]), -- null for scalar
        ("weight", weight, [scalar, plane, line, point, dualScalar, motor, flector]), -- null for pseudoscalar
        ("bulk", bulk, [plane, line, point, pscalar, dualScalar, motor, flector]), -- null for scalar
        ("reverse", rev, structs),
        ("negate", negate, structs),
        ("dual", rcompl, [plane, line, point])
      ]

    binaryOpsPga3d :: BinaryOpsTable PGA3D
    binaryOpsPga3d =
      [ ("plus", (+), [(a, a) | a <- structs]),
        ("minus", (-), [(a, a) | a <- structs]),
        ("scale", (*), [(scalar, a) | a <- structs]),
        ("meet", wedge, [(plane, plane), (plane, line), (line, plane), (plane, point), (point, plane), (line, line)]),
        ("join", regressive, [(point, point), (point, line), (line, point), (point, plane), (plane, point), (line, line)]),
        ("sandwich", \a op -> hat op * a * rev op, liftA2 (,) ops ops),
        ("compose", (*), [(a, b) | a <- ops, b <- ops]),
        ("inner", lcontr, [(plane, line), (plane, point), (line, point), (plane, plane), (line, line), (point, point)])
      ]

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["pga3d"] -> pga3d
    ["pga2d"] -> pga2d
    [] -> pga2d
    _ -> die "usage: clifford-exe [pga2d|pga3d]"
