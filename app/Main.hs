{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE RecordWildCards #-}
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
  deriving stock (Functor, Foldable, Traversable, Eq, Show)

type BStruct σs = Struct (Vec σs)

type RStruct = Struct (Polynomial Int Var)

type Vec σs = SymbolicMultivector σs Var

-- | PGA -> VGA, by discarding the ideal part
euclidean :: MV (Degenerate :* σs) a -> MV σs a
euclidean (a :+ _) = a

-- | VGA -> PGA, by simple embedding
homogeneous :: (Num a, KnownSignature σs) => MV σs a -> MV (Degenerate :* σs) a
homogeneous v = v :+ 0

-- | A VGA vector as the PGA point at that position, with unit weight.
toPoint :: (Num a, KnownSignature σs) => MV σs a -> MV (Degenerate :* σs) a
toPoint p = rcompl (p :+ 1)

-- | A PGA point as its VGA position vector. Only correct for weight-1 points:
-- 'Ring' has no division, so the generated code cannot normalize.
fromPoint :: (Num a) => MV (Degenerate :* σs) a -> MV σs a
fromPoint = euclidean . lcompl

-- | The metric dot product.
--
-- The reverse is what makes @dot a a@ agree with the scalar part of
-- @squared_norm a@ (which is @rev a * a@); a bare left contraction disagrees
-- in sign on grades 2 and 3.
dot :: (Num a, KnownSignature σs) => MV σs a -> MV σs a -> MV σs a
dot a b = lcontr (rev a) b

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
  let header = concat ["pub fn ", name, "<T: Ring + Copy>(", args', ") -> ", ret.name, "<T>"]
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

-- | Like 'unaryOp', with a result in a different algebra.
-- The generated function name also contains the return type.
convertOp :: (KnownSignature σs) => String -> (Vec σs -> Vec τs) -> [BStruct τs] -> BStruct σs -> Lines
convertOp name op rets a =
  let ret = projectInto (op (mkVec a 0)) rets
   in renderFn (intercalate "_" [name, a.name, ret.name]) [a.name] ret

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

type ConversionTable σs τs = [(String, Vec σs -> Vec τs, [BStruct σs])]

renderConversions :: (KnownSignature σs) => String -> [BStruct τs] -> ConversionTable σs τs -> IO ()
renderConversions title rets convs = do
  putStrLn $ "//// " <> title <> " ////"
  forM_ convs $ \(opname, op, args) ->
    forM_ args $ \arg ->
      putStrLn . unlines $ convertOp opname op rets arg

type BinaryOpsTable σs = [(String, Vec σs -> Vec σs -> Vec σs, [(BStruct σs, BStruct σs)])]

renderBinaryOps :: (KnownSignature σs) => [BStruct σs] -> BinaryOpsTable σs -> IO ()
renderBinaryOps rets ops = do
  putStrLn "//// binary ops ////"
  forM_ ops $ \(opname, op, args) -> do
    putStrLn $ "// " <> opname <> " //"
    forM_ args $ \(a, b) ->
      putStrLn . unlines $ binaryOp opname op rets a b

data Vga2d = Vga2d {scalar, vector, pscalar, rotor :: BStruct VGA2D}

vga2dStructs :: Vga2d
vga2dStructs = Vga2d {..}
  where
    [x, y] = basisVectors :: [Vec VGA2D]
    scalar = Struct "Scalar" [("s", 1)]
    vector = Struct "Vector" [("x", x), ("y", y)]
    pscalar = Struct "PScalar" [("xy", x * y)]
    rotor = Struct "Rotor" (scalar.fields <> pscalar.fields)

vga2dAll :: [BStruct VGA2D]
vga2dAll = [v.scalar, v.vector, v.pscalar, v.rotor] where v = vga2dStructs

vga2d :: IO ()
vga2d = do
  putStrLn . unlines $
    [ "#![allow(non_snake_case)]",
      "#![allow(dead_code)]",
      "",
      "use super::*;",
      "use crate::algebra::Ring;"
    ]
  renderUpcasts structs
  renderUnaryOps structs unaryOps
  renderBinaryOps structs binaryOps
  where
    Vga2d {..} = vga2dStructs

    structs = vga2dAll
    ops = [vector, rotor]

    unaryOps :: UnaryOpsTable VGA2D
    unaryOps =
      [ ("squared_norm", \v -> rev v * v, structs),
        ("reverse", rev, [rotor]),
        ("negate", negate, structs)
      ]

    binaryOps :: BinaryOpsTable VGA2D
    binaryOps =
      [ ("plus", (+), [(a, a) | a <- structs]),
        ("minus", (-), [(a, a) | a <- structs]),
        ("scale", (*), [(scalar, a) | a <- structs]),
        ("wedge", wedge, [(vector, vector)]),
        ("sandwich", \a op -> hat op * a * rev op, [(a, rotor) | a <- ops]),
        ("compose", (*), [(rotor, rotor)]),
        ("dot", dot, [(vector, vector)])
      ]

data Vga3d = Vga3d {scalar, vector, bivector, pscalar, rotor :: BStruct VGA3D}

vga3dStructs :: Vga3d
vga3dStructs = Vga3d {..}
  where
    [x, y, z] = basisVectors :: [Vec VGA3D]
    scalar = Struct "Scalar" [("s", 1)]
    vector = Struct "Vector" [("x", x), ("y", y), ("z", z)]
    bivector = Struct "Bivector" [("yz", y * z), ("zx", z * x), ("xy", x * y)]
    pscalar = Struct "PScalar" [("xyz", x * y * z)]
    rotor = Struct "Rotor" (scalar.fields <> bivector.fields)

vga3dAll :: [BStruct VGA3D]
vga3dAll = [v.scalar, v.vector, v.bivector, v.pscalar, v.rotor] where v = vga3dStructs

vga3d :: IO ()
vga3d = do
  putStrLn . unlines $
    [ "#![allow(non_snake_case)]",
      "#![allow(dead_code)]",
      "",
      "use super::*;",
      "use crate::algebra::Ring;"
    ]
  renderUpcasts structs
  renderUnaryOps structs unaryOps
  renderBinaryOps structs binaryOps
  where
    Vga3d {..} = vga3dStructs

    structs = vga3dAll
    ops = [vector, bivector, rotor]

    unaryOps :: UnaryOpsTable VGA3D
    unaryOps =
      [ ("squared_norm", \v -> rev v * v, structs),
        ("reverse", rev, [bivector, rotor]),
        ("negate", negate, structs),
        ("dual", rcompl, [vector, bivector])
      ]

    binaryOps :: BinaryOpsTable VGA3D
    binaryOps =
      [ ("plus", (+), [(a, a) | a <- structs]),
        ("minus", (-), [(a, a) | a <- structs]),
        ("scale", (*), [(scalar, a) | a <- structs]),
        ("wedge", wedge, [(vector, vector), (vector, bivector), (bivector, vector)]),
        ("sandwich", \a op -> hat op * a * rev op, [(a, rotor) | a <- ops]),
        ("compose", (*), [(rotor, rotor)]),
        ("dot", dot, [(vector, vector), (vector, bivector), (bivector, bivector)])
      ]

pga2d :: IO ()
pga2d = do
  putStrLn . unlines $
    [ "#![allow(non_snake_case)]",
      "#![allow(dead_code)]",
      "",
      "use super::super::vga2d::*;",
      "use super::*;",
      "use crate::algebra::Ring;"
    ]
  renderUpcasts structs
  renderUnaryOps structs unaryOps
  renderBinaryOps structs binaryOps
  renderConversions "vga2d -> pga2d" structs fromVga
  renderConversions "pga2d -> vga2d" vga2dAll toVga
  where
    [w, x, y] = basisVectors :: [Vec PGA2D]

    vga = vga2dStructs

    fromVga :: ConversionTable VGA2D PGA2D
    fromVga =
      [ ("convert", homogeneous, [vga.vector, vga.rotor]),
        ("convert", toPoint, [vga.vector])
      ]

    toVga :: ConversionTable PGA2D VGA2D
    toVga =
      [ ("convert", euclidean, [line, motor]),
        ("convert", fromPoint, [point])
      ]

    scalar, line, point, pscalar, motor, flector :: BStruct PGA2D
    scalar = Struct "Scalar" [("s", 1)]
    line = Struct "Line" [("w", w), ("x", x), ("y", y)]
    -- Blades chosen so they line up with vga2d, i.e. converting to a point just adds a 1
    point = Struct "Point" [("yw", y * w), ("wx", w * x), ("xy", x * y)]
    pscalar = Struct "PScalar" [("wxy", w * x * y)]
    motor = Struct "Motor" (scalar.fields <> point.fields)
    flector = Struct "Flector" (line.fields <> pscalar.fields)

    structs = [scalar, line, point, pscalar, motor, flector]
    ops = [line, point, motor, flector]

    unaryOps :: UnaryOpsTable PGA2D
    unaryOps =
      [ ("weight_squared_norm", \v -> rev v * v, [scalar, line, point, motor, flector]), -- Null for Pseudoscalar
        ("componentwise_squared_norm", \v -> mkScalar (cdot v v), structs),
        ("bulk_squared_norm", \v -> rev (rcompl v) * (rcompl v), [line, point, motor, flector, pscalar]), -- null for scalar
        ("weight", weight, [scalar, line, point, motor, flector]), -- null for pseudoscalar
        ("bulk", bulk, [line, point, pscalar, motor, flector]), -- null for scalar
        ("reverse", rev, [scalar, line, point, motor, flector]), -- redundant with negate for pseudoscalar
        ("negate", negate, structs),
        ("dual", rcompl, [line, point]) -- what's the proper metric norm?
      ]

    binaryOps :: BinaryOpsTable PGA2D
    binaryOps =
      [ ("plus", (+), [(a, a) | a <- structs]),
        ("minus", (-), [(a, a) | a <- structs]),
        ("scale", (*), [(scalar, a) | a <- structs]),
        ("meet", wedge, [(line, line), (line, point), (point, line)]),
        ("join", regressive, [(point, point), (point, line), (line, point)]),
        ("sandwich", \a op -> hat op * a * rev op, (liftA2 (,) ops ops)),
        ("compose", (*), [(a, b) | a <- ops, b <- ops]),
        ("inner", dot, [(line, point), (line, line)])
      ]

pga3d :: IO ()
pga3d = do
  putStrLn . unlines $
    [ "#![allow(non_snake_case)]",
      "#![allow(dead_code)]",
      "",
      "use super::super::vga3d::*;",
      "use super::*;",
      "use crate::algebra::Ring;"
    ]
  renderUpcasts structs
  renderUnaryOps structs unaryOps
  renderBinaryOps structs binaryOps
  renderConversions "vga3d -> pga3d" structs fromVga
  renderConversions "pga3d -> vga3d" vga3dAll toVga
  where
    [w, x, y, z] = basisVectors :: [Vec PGA3D]

    vga = vga3dStructs

    fromVga :: ConversionTable VGA3D PGA3D
    fromVga =
      [ ("convert", homogeneous, [vga.vector, vga.bivector, vga.rotor]),
        ("convert", toPoint, [vga.vector])
      ]

    toVga :: ConversionTable PGA3D VGA3D
    toVga =
      [ ("convert", euclidean, [plane, line, motor]),
        ("convert", fromPoint, [point])
      ]

    scalar, plane, line, point, pscalar, dualScalar, motor, flector :: BStruct PGA3D
    scalar = Struct "Scalar" [("s", 1)]
    plane = Struct "Plane" [("w", w), ("x", x), ("y", y), ("z", z)]
    -- The euclidean half is vga3d's Bivector
    line = Struct "Line" [("wx", w * x), ("wy", w * y), ("wz", w * z), ("yz", y * z), ("zx", z * x), ("xy", x * y)]
    -- Blades chosen so they line up with vga, i.e. converting to a point just adds a 1
    point = Struct "Point" [("wzy", w * z * y), ("wxz", w * x * z), ("wyx", w * y * x), ("xyz", x * y * z)]
    pscalar = Struct "PScalar" [("wxyz", w * x * y * z)]
    dualScalar = Struct "DualScalar" (scalar.fields <> pscalar.fields)
    motor = Struct "Motor" (scalar.fields <> line.fields <> pscalar.fields)
    flector = Struct "Flector" (plane.fields <> point.fields)

    structs = [scalar, plane, line, point, pscalar, dualScalar, motor, flector]
    ops = [plane, line, point, motor, flector]

    unaryOps :: UnaryOpsTable PGA3D
    unaryOps =
      [ ("weight_squared_norm", \v -> rev v * v, [scalar, plane, line, point, motor, flector]), -- Null for Pseudoscalar
        ("componentwise_squared_norm", \v -> mkScalar (cdot v v), structs),
        ("bulk_squared_norm", \v -> rev (rcompl v) * rcompl v, [plane, line, point, pscalar, motor, flector]), -- null for scalar
        ("weight", weight, [scalar, plane, line, point, dualScalar, motor, flector]), -- null for pseudoscalar
        ("bulk", bulk, [plane, line, point, pscalar, dualScalar, motor, flector]), -- null for scalar
        ("reverse", rev, [scalar, plane, line, point, motor, flector]), -- identity for pseudoscalar and dual scalar
        ("negate", negate, structs),
        ("dual", rcompl, [plane, line, point])
      ]

    binaryOps :: BinaryOpsTable PGA3D
    binaryOps =
      [ ("plus", (+), [(a, a) | a <- structs]),
        ("minus", (-), [(a, a) | a <- structs]),
        ("scale", (*), [(scalar, a) | a <- structs]),
        ("scale", (*), [(dualScalar, a) | a <- [line, motor, flector]]),
        ("meet", wedge, [(plane, plane), (plane, line), (line, plane), (plane, point), (point, plane), (line, line)]),
        ("join", regressive, [(point, point), (point, line), (line, point), (point, plane), (plane, point), (line, line)]),
        ("sandwich", \a op -> hat op * a * rev op, liftA2 (,) ops ops),
        ("compose", (*), [(a, b) | a <- ops, b <- ops]),
        ("inner", dot, [(plane, line), (plane, point), (line, point), (plane, plane), (line, line), (point, point)])
      ]

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["vga2d"] -> vga2d
    ["vga3d"] -> vga3d
    ["pga2d"] -> pga2d
    ["pga3d"] -> pga3d
    [] -> pga2d
    _ -> die $ "usage: clifford-exe [vga2d|vga3d|pga2d|pga3d]"
