{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE StrictData #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}

module Clifford.Multivector
  ( Multivector (..),
    MV,
    toBasisList,
    rev,
    normSquared,
    gradeProject,
    weight,
    bulk,
    wedge,
    hat,
    rcompl,
    lcompl,
    regressive,
    mkScalar,
    cdot,
    subst,
    gradeMap,
    bladeMap,
    liftMV2,
    generateM,
    (/\),
    (\/),
    lcontr,
    rcontr,
    basisBlades,
    basisVectors,
    mvfold,
  )
where

import Clifford.Notation (Notation (..), foldTerms, unicodeMath)
import Clifford.Signature
  ( KnownSignature (signatureVal),
    SMetric (..),
    SSignature (..),
    Signature (..),
  )
import Clifford.Util (showSub)
import Data.List (sortOn)
import Data.String (IsString (..))

-- | A multivector in a Clifford algebra of a given 'Signature'.
data Multivector σs a where
  -- | A scalar
  Scalar :: a -> Multivector SNil a
  -- | A multivector of the form a + e b
  -- This follows the shape of Data.Complex, but putting the basis vector in front keeps them sorted in signature order.
  (:+) ::
    Multivector σs a ->
    Multivector σs a ->
    Multivector (σ :* σs) a

-- Alias for 'Multivector'.
type MV = Multivector

infixr 6 :+

deriving stock instance Functor (Multivector σs)

deriving stock instance Foldable (Multivector σs)

deriving stock instance Traversable (Multivector σs)

deriving stock instance (Eq a) => Eq (Multivector σs a)

_sigReplicate :: forall σs a. SSignature σs -> a -> MV σs a
_sigReplicate sig a = go sig
  where
    go :: forall σs'. SSignature σs' -> MV σs' a
    go SSNil = Scalar a
    go (SSCons _ σs) = go σs :+ go σs

_sigScalar :: forall σs a. SSignature σs -> a -> a -> MV σs a
_sigScalar sig zero one = go sig
  where
    go :: forall σs'. SSignature σs' -> MV σs' a
    go SSNil = Scalar one
    go (SSCons _ σs) = go σs :+ _sigReplicate σs zero

-- TODO Rename scalar, rename this to scalar
mkScalar :: forall σs a. (Num a, KnownSignature σs) => a -> MV σs a
mkScalar = _sigScalar signatureVal 0

_zero :: (Num a) => SSignature σs -> MV σs a
_zero sig = _sigReplicate sig 0

_one :: (Num a) => SSignature σs -> MV σs a
_one sig = _sigScalar sig 0 1

-- | @liftA2@ for without the @KnownSignature@ constraint.
liftMV2 :: forall σs a b c. (a -> b -> c) -> MV σs a -> MV σs b -> MV σs c
liftMV2 f = go
  where
    go :: forall σs'. MV σs' a -> MV σs' b -> MV σs' c
    go (Scalar a) (Scalar b) = Scalar (f a b)
    go (a :+ b) (c :+ d) = go a c :+ go b d

-- | Map a function over a Multivector, passing along the grade of each element
gradeMap :: forall σs a b. (Int -> a -> b) -> MV σs a -> MV σs b
gradeMap f = go 0
  where
    go :: forall σs'. Int -> MV σs' a -> MV σs' b
    go grade (Scalar a) = Scalar (f grade a)
    go !grade (a :+ b) = go grade a :+ go (succ grade) b

-- | Map a function over a Multivector, passing along the basis blade of each element
bladeMap :: forall σs a b. ([Int] -> a -> b) -> MV σs a -> MV σs b
bladeMap f = go [] 0
  where
    go :: forall σs'. [Int] -> Int -> MV σs' a -> MV σs' b
    go blades _ (Scalar a) = Scalar (f (reverse blades) a)
    go blades !grade (a :+ b) =
      let grade' = succ grade
       in go blades grade' a :+ go (grade : blades) grade' b

hat :: (Num a) => MV σs a -> MV σs a
hat = gradeMap $ \n a -> if even n then a else negate a

rev :: (Num a) => MV σs a -> MV σs a
rev = gradeMap $ \n a -> if even (div n 2) then a else negate a

normSquared :: (Num a, KnownSignature σs) => MV σs a -> a
normSquared a = scalar (rev a * a)

gradeProject :: (Num a) => Int -> MV σs a -> MV σs a
gradeProject grade = gradeMap $ \n a -> if grade == n then a else 0

-- | The parts that have no degenerate basis elements.
-- @v = weight v + bulk v@
weight :: forall σs a. (Num a, KnownSignature σs) => MV σs a -> MV σs a
weight = go signatureVal
  where
    go :: forall σs'. SSignature σs' -> MV σs' a -> MV σs' a
    go SSNil s = s
    go (SSCons SDegenerate σs) (a :+ b) = go σs a :+ (0 <$ b)
    go (SSCons _ σs) (a :+ b) = go σs a :+ go σs b

-- | The parts that have a degenerate basis elements.
-- @v = weight v + bulk v@
bulk :: forall σs a. (Num a, KnownSignature σs) => MV σs a -> MV σs a
bulk = go signatureVal
  where
    go :: forall σs'. SSignature σs' -> MV σs' a -> MV σs' a
    go SSNil _ = Scalar 0
    go (SSCons SDegenerate σs) (a :+ b) = go σs a :+ b
    go (SSCons _ σs) (a :+ b) = go σs a :+ go σs b

scalar :: MV σs a -> a
scalar (Scalar a) = a
scalar (a :+ _) = scalar a

-- | The right complement, i.e. m * rcompl m = i for any basis multivector i.
-- Also called the _dual_.
rcompl :: (Num a) => MV σs a -> MV σs a
rcompl (Scalar a) = Scalar a
rcompl (a :+ b) = rcompl b :+ rcompl (hat a)

-- TODO can we do a single hat at the end? what grades are and aren't flipped deserves further meditation

-- | The left complement, i.e. lcompl m * m = i for any basis multivector i
-- Also called the _undual_.
lcompl :: (Num a) => MV σs a -> MV σs a
lcompl (Scalar a) = Scalar a
lcompl (a :+ b) = hat (lcompl b) :+ lcompl a

(/\), (\/) :: (Num a) => MV σs a -> MV σs a -> MV σs a
(/\) = wedge
(\/) = regressive

-- | (+)/(^+^) with fewer constaints
plus :: (Num a) => MV σs a -> MV σs a -> MV σs a
plus = liftMV2 (+)

-- | (-)/(^-^) with fewer constaints
minus :: (Num a) => MV σs a -> MV σs a -> MV σs a
minus = liftMV2 (-)

--- Products ---

geometric :: forall σs a. (Num a, KnownSignature σs) => MV σs a -> MV σs a -> MV σs a
geometric = go signatureVal
  where
    go :: SSignature σs' -> MV σs' a -> MV σs' a -> MV σs' a
    go _ (Scalar a) (Scalar b) = Scalar (a * b)
    go (SSCons σ σs) (a :+ b) (c :+ d) = case σ of
      SPositive -> plus ac bd :+ plus bc ad
      SDegenerate -> ac :+ plus bc ad
      SNegative -> minus ac bd :+ plus bc ad
      where
        ac = go σs a c
        bd = go σs (hat b) d
        bc = go σs b c
        ad = go σs (hat a) d

lcontr :: forall σs a. (Num a, KnownSignature σs) => MV σs a -> MV σs a -> MV σs a
lcontr = go signatureVal
  where
    go :: SSignature σs' -> MV σs' a -> MV σs' a -> MV σs' a
    go _ (Scalar a) (Scalar b) = Scalar (a * b)
    go (SSCons σ σs) (a :+ b) (c :+ d) = case σ of
      SPositive -> plus ac bd :+ ad
      SDegenerate -> ac :+ ad
      SNegative -> minus ac bd :+ ad
      where
        ac = go σs a c
        bd = go σs (hat b) d
        ad = go σs (hat a) d

rcontr :: forall σs a. (Num a, KnownSignature σs) => MV σs a -> MV σs a -> MV σs a
rcontr = go signatureVal
  where
    go :: SSignature σs' -> MV σs' a -> MV σs' a -> MV σs' a
    go _ (Scalar a) (Scalar b) = Scalar (a * b)
    go (SSCons σ σs) (a :+ b) (c :+ d) = case σ of
      SPositive -> plus ac bd :+ bc
      SDegenerate -> ac :+ bc
      SNegative -> minus ac bd :+ bc
      where
        ac = go σs a c
        bd = go σs (hat b) d
        bc = go σs b c

byGrade :: Multivector σs a -> [[a]]
byGrade (Scalar a) = [[a]]
byGrade (a :+ b) = merge ([] : byGrade b) (byGrade a)
  where
    merge (x : xs) (y : ys) = (x <> y) : merge xs ys
    merge xs ys = xs <> ys

-- This is the same as treating every metric as degenerate
wedge :: (Num a) => MV σs a -> MV σs a -> MV σs a
wedge (Scalar a) (Scalar b) = Scalar (a * b)
wedge (a :+ b) (c :+ d) = wedge a c :+ (wedge b c `plus` wedge (hat a) d)

regressive :: (Num a) => MV σs a -> MV σs a -> MV σs a
regressive a b = lcompl $ wedge (rcompl a) (rcompl b)

-- | Componentwise dot.
-- Useful for measuring if two things are orthogonal, or for extracting a certain basis element.
cdot :: (Num a) => MV σs a -> MV σs a -> a
cdot (Scalar a) (Scalar b) = a * b
cdot (a :+ b) (c :+ d) = cdot a c + cdot b d

-- | Monad-style substitution of multivectors for coefficients.
--
-- @subst mkScalar == id@.
subst :: forall σs a b. (Num b, KnownSignature σs) => (a -> MV σs b) -> MV σs a -> MV σs b
subst f = go signatureVal id
  where
    go :: forall σs'. SSignature σs' -> (MV σs' b -> MV σs b) -> MV σs' a -> MV σs b
    go SSNil _ (Scalar a) = f a
    go (SSCons _ σs) k (a :+ b) = go σs k' a `plus` (k σ * go σs k' b)
      where
        k' a = k (a :+ _zero σs)
        σ = _zero σs :+ _one σs

generateM :: forall σs m a. (Applicative m, KnownSignature σs) => ([Int] -> m a) -> m (Multivector σs a)
generateM f = go 0 [] signatureVal
  where
    go :: Int -> [Int] -> SSignature σs' -> m (MV σs' a)
    go _ grades SSNil = Scalar <$> f grades
    go grade grades (SSCons _ ss) =
      let !grade' = grade + 1
       in liftA2
            (:+)
            (go grade' grades ss)
            (go grade' (grade : grades) ss)

-- | The non-zero components, as coefficient/blade pairs.
--
-- Ordered by grade, then lexicographically within each grade, e.g.
-- [], [0], [1], [2], [0,1], [0,2], [1,2], [0,1,2]
toBasisList :: forall σs a. (Num a, Eq a) => Multivector σs a -> [(a, [Int])]
toBasisList = sortOn (\(_, bs) -> (length bs, bs)) . go [] [] 0
  where
    go :: forall σs'. [Int] -> [(a, [Int])] -> Int -> Multivector σs' a -> [(a, [Int])]
    go grades k _ (Scalar a) = if a == 0 then k else (a, reverse grades) : k
    go grades k grade (a :+ b) =
      let grade' = succ grade
       in go grades (go (grade : grades) k grade' b) grade' a

instance (Num a, KnownSignature σs) => Num (MV σs a) where
  (+) = plus
  (-) = minus
  (*) = geometric
  fromInteger = mkScalar . fromInteger
  negate = fmap negate
  abs = error "abs does not make sense for multivectors"
  signum = error "signum does not make sense for multivectors"

instance (KnownSignature σs) => Applicative (MV σs) where
  pure = _sigReplicate signatureVal
  liftA2 = liftMV2

instance (Ord a, Num a, Show a) => Show (Multivector σs a) where
  showsPrec prec mv = mvfold (unicodeMath $ \bs _ -> showString $ 'e' : concatMap showSub bs) mv prec

instance (Num a, KnownSignature σs, IsString a) => IsString (Multivector σs a) where
  fromString = mkScalar . fromString

-- TODO make this agree with toBasisList
basisBlades :: forall σs a. (Num a, KnownSignature σs) => [MV σs a]
basisBlades = go [] id signatureVal
  where
    go :: forall σs' k. [k] -> (MV σs' a -> k) -> SSignature σs' -> [k]
    go tail k SSNil = k (Scalar 1) : tail
    go tail k (SSCons _ σs) =
      go
        (go tail (k . (_zero σs :+)) σs)
        (k . (:+ _zero σs))
        σs

basisVectors :: forall σs a. (Num a, KnownSignature σs) => [MV σs a]
basisVectors = go signatureVal id
  where
    go :: forall σs' k. SSignature σs' -> (MV σs' a -> k) -> [k]
    go SSNil _ = []
    go (SSCons _ σs) k = k (_zero σs :+ _one σs) : go σs (k . (:+ _zero σs))

mvfold :: forall σs coeff a. (Eq coeff, Num coeff) => Notation coeff [Int] a -> MV σs coeff -> a
mvfold n@(Notation {..}) mv = foldTerms n positiveTerm (toBasisList mv)
  where
    positiveTerm :: coeff -> [Int] -> a
    positiveTerm c [] = coeff c
    positiveTerm c bs
      | isUnit c = var bs 1
      | otherwise = coeff c `lmul` var bs 1
