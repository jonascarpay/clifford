{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE StrictData #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}

module Clifford.Multivector
  ( Multivector (..),
    toBasisList,
    rev,
    normSquared,
    wedge,
    gradeProject,
    dual,
    undual,
    regressive,
    gradeMap,
    bladeMap,
    (/\),
    (\/),
    meet,
    join,
    splitGrades,
    Grades (..),
  )
where

import Clifford.Algebra (Algebra (..), CliffordAlgebra (..))
import Clifford.Signature (KnownMetric (..), Metric (..), Signature (..))
import Control.Lens (Lens', under, view)
import Data.List.NonEmpty (NonEmpty)
import Data.Proxy (Proxy (..))
import Data.String (IsString (..))
import Linear.Vector (Additive (..))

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

type Scalar = Multivector SNil

-- Internal alias for 'Multivector'.
type MV = Multivector

infixr 6 :+

deriving stock instance Functor (Multivector σs)

deriving stock instance Foldable (Multivector σs)

deriving stock instance Traversable (Multivector σs)

deriving stock instance (Eq a) => Eq (Multivector σs a)

-- Applicative --

instance Applicative Scalar where
  pure = Scalar
  Scalar f <*> Scalar a = Scalar (f a)
  liftA2 = liftMV2

instance (Applicative (MV σs)) => Applicative (MV (σ :* σs)) where
  pure a = pure a :+ pure a
  (a :+ b) <*> (c :+ d) = (a <*> c) :+ (b <*> d)
  liftA2 = liftMV2

liftMV2 :: forall σs a b c. (a -> b -> c) -> MV σs a -> MV σs b -> MV σs c
liftMV2 f = go
  where
    go :: forall σs'. MV σs' a -> MV σs' b -> MV σs' c
    go (Scalar a) (Scalar b) = Scalar (f a b)
    go (a :+ b) (c :+ d) = go a c :+ go b d

-- Additive (linear) --

instance Additive Scalar where
  zero = Scalar 0
  liftI2 = liftMV2
  liftU2 = liftMV2

instance (Additive (MV σs)) => Additive (MV (σ :* σs)) where
  zero = zero :+ zero
  liftI2 = liftMV2
  liftU2 = liftMV2

-- operations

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

normSquared :: (Num a, Algebra (MV σs)) => MV σs a -> a
normSquared a = view _scalar (rev a * a)

-- | (+)/(^+^) with fewer constaints
plus :: (Num a) => MV σs a -> MV σs a -> MV σs a
plus = liftMV2 (+)

-- This is the same as treating every metric as degenerate
wedge :: (Num a) => MV σs a -> MV σs a -> MV σs a
wedge (Scalar a) (Scalar b) = Scalar (a * b)
wedge (a :+ b) (c :+ d) = wedge a c :+ (wedge b c `plus` wedge (hat a) d)

gradeProject :: (Num a) => Int -> MV σs a -> MV σs a
gradeProject grade = gradeMap $ \n a -> if grade == n then a else 0

-- | The right complement, i.e. m * dual m = i for any basis multivector i
dual :: (Num a) => MV σs a -> MV σs a
-- TODO can we do a single hat at the end? what grades are and aren't flipped deserves further meditation
dual (Scalar a) = Scalar a
dual (a :+ b) = dual b :+ dual (hat a)

-- | The left complement, i.e. dual m * m = i for any basis multivector i
undual :: (Num a) => MV σs a -> MV σs a
undual (Scalar a) = Scalar a
undual (a :+ b) = hat (undual b) :+ undual a

regressive :: (Num a) => MV σs a -> MV σs a -> MV σs a
regressive a b = undual $ wedge (dual a) (dual b)

(/\), (\/), meet, join :: (Num a) => MV σs a -> MV σs a -> MV σs a
(/\) = wedge
(\/) = regressive
meet = regressive
join = wedge

-- regressive2 a b = undual $ wedge (dual a) (dual b)

-- lenses

_scalar :: forall σs a. Lens' (MV σs a) a
_scalar = _scalar'
  where
    _scalar' :: forall f. (Functor f) => (a -> f a) -> MV σs a -> f (MV σs a)
    _scalar' f = go
      where
        go :: forall σs'. MV σs' a -> f (MV σs' a)
        go (Scalar a) = Scalar <$> f a
        go (a :+ b) = (:+ b) <$> go a

-- Algebra

instance Algebra Scalar where
  unital = Scalar
  mult (Scalar a) (Scalar b) = Scalar (a * b)

instance (Algebra (MV σs), KnownMetric σ) => Algebra (MV (σ :* σs)) where
  unital a = unital a :+ zero

  -- TODO can we do a single hat at the end?
  mult (a :+ b) (c :+ d) = case metricVal (Proxy @σ) of
    -- (a :+ eb) (c :+ ed)
    -- ac + ebc + aed + ebed
    -- ac + ebc + ea'd + σb'd
    -- (ac + σb'd) :+ e(bc + a'd)
    Positive -> (ac + bd) :+ (bc + ad)
    Degenerate -> ac :+ (bc + ad)
    Negative -> (ac - bd) :+ (bc + ad)
    where
      ac = mult a c
      bd = mult (hat b) d
      bc = mult b c
      ad = mult (hat a) d

-- Num
instance (Num a, Algebra (MV σs)) => Num (MV σs a) where
  (+) = liftMV2 (+)
  (-) = liftMV2 (-)
  (*) = mult
  fromInteger = unital . fromInteger
  negate = fmap negate
  abs = error "abs does not make sense for multivectors"
  signum = error "signum does not make sense for multivectors"

-- CliffordAlgebra

instance CliffordAlgebra Scalar where
  basis = []
  lcontr (Scalar a) (Scalar b) = Scalar (a * b)
  rcontr (Scalar a) (Scalar b) = Scalar (a * b)

instance (CliffordAlgebra (MV σs), KnownMetric σ) => CliffordAlgebra (MV (σ :* σs)) where
  basis = (zero :+ unital 1) : fmap (:+ zero) basis
  lcontr (a :+ b) (c :+ d) = case metricVal (Proxy @σ) of
    Positive -> (ac + bd) :+ ad
    Degenerate -> ac :+ ad
    Negative -> (ac - bd) :+ ad
    where
      ac = lcontr a c
      bd = lcontr (hat b) d
      ad = lcontr (hat a) d

  rcontr (a :+ b) (c :+ d) = case metricVal (Proxy @σ) of
    Positive -> (ac + bd) :+ bc
    Degenerate -> ac :+ bc
    Negative -> (ac - bd) :+ bc
    where
      ac = rcontr a c
      bd = rcontr (hat b) d
      bc = rcontr b c

-- Show

toBasisList :: forall σs a. (Num a, Eq a) => Multivector σs a -> [(a, [Int])]
toBasisList = go [] [] 0
  where
    go :: forall σs'. [Int] -> [(a, [Int])] -> Int -> Multivector σs' a -> [(a, [Int])]
    go grades k _ (Scalar a) = if a == 0 then k else (a, reverse grades) : k
    go grades k grade (a :+ b) =
      let grade' = succ grade
       in go grades (go (grade : grades) k grade' b) grade' a

instance (Eq a, Num a, Show a) => Show (Multivector σs a) where
  show mv = show (toBasisList mv)

instance (Num a, Algebra (Multivector σs), IsString a) => IsString (Multivector σs a) where
  fromString = unital . fromString

data Grades σs a where
  G0 :: [a] -> Grades SNil a
  GS :: [a] -> Grades σs a -> Grades (σ :* σs) a

deriving stock instance (Show a) => Show (Grades σs a)

splitGrades :: forall σs a. Multivector σs a -> Grades σs a
splitGrades mv = dist mv (nil mv)
  where
    nil :: forall σs' a b. MV σs' a -> Grades σs' b
    nil (Scalar _) = G0 []
    nil (a :+ _) = GS [] (nil a)

    dist :: forall m1 m2 a. MV m1 a -> Grades m2 a -> Grades m2 a
    dist (Scalar a) (G0 as) = G0 (a : as)
    dist (Scalar a) (GS as t) = GS (a : as) t
    dist (a :+ b) (GS as t) = dist b (GS as (dist a t))
    dist (_ :+ _) (G0 _) = error "impossible"
