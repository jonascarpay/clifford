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
import Data.Foldable
import Data.List (intercalate)
import Data.Maybe (isJust, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set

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

[w, x, y] = basisVectors :: [Vec PGA2D]

scalar, line, point, pscalar, motor :: BStruct PGA2D
scalar = Struct "Scalar" [("s", 1)]
line = Struct "Line" [("w", w), ("x", x), ("y", y)]
point = Struct "Point" [("wx", w * x), ("wy", w * y), ("xy", x * y)]
pscalar = Struct "PScalar" [("wxy", w * x * y)]
motor = Struct "Motor" (scalar.fields <> point.fields)

flector = Struct "Flector" (line.fields <> pscalar.fields)

structsPga2d :: [BStruct PGA2D]
structsPga2d = [scalar, line, point, pscalar, motor, flector]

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

unaryOpsPga2d :: UnaryOpsTable PGA2D
unaryOpsPga2d =
  [ ("weight_squared_norm", \v -> rev v * v, [scalar, line, point, motor, flector]), -- Null for Pseudoscalar
    ("componentwise_squared_norm", \v -> mkScalar (cdot v v), structsPga2d),
    ("bulk_squared_norm", \v -> rev (rcompl v) * (rcompl v), [line, point, motor, flector, pscalar]), -- null for scalar
    ("weight", weight, [scalar, line, point, motor, flector]), -- null for pseudoscalar
    ("bulk", bulk, [line, point, pscalar, motor, flector]), -- null for scalar
    ("reverse", rev, structsPga2d),
    ("negate", negate, structsPga2d),
    ("dual", rcompl, [line, point]) -- what's the proper metric norm?
  ]
  where

binaryOpsPga2d :: BinaryOpsTable PGA2D
binaryOpsPga2d =
  [ ("plus", (+), [(a, a) | a <- structsPga2d]),
    ("minus", (-), [(a, a) | a <- structsPga2d]),
    ("scale", (*), [(scalar, a) | a <- structsPga2d]),
    ("meet", wedge, [(line, line), (line, point), (point, line)]),
    ("join", regressive, [(point, point), (point, line), (line, point)]),
    ("sandwich", \a op -> hat op * a * rev op, (liftA2 (,) ops ops)),
    ("compose", (*), [(a, b) | a <- ops, b <- ops]),
    ("drop", lcontr, [(line, point)]),
    ("dot", lcontr, [(line, line)])
  ]
  where
    ops = [line, point, motor, flector]

main :: IO ()
main = do
  renderUpcasts structsPga2d
  renderUnaryOps structsPga2d unaryOpsPga2d
  renderBinaryOps structsPga2d binaryOpsPga2d
