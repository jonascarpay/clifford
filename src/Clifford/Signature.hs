{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}

-- | The type-level description of a Clifford algebra: an ordered list of
--   generators, each tagged with the sign of its square (its /metric/).
module Clifford.Signature where

-- | A signature is a type-level list of 'Metric's.
data Signature = SNil | Metric :* Signature

-- | The square of a generator: @+1@, @-1@, or @0@.
data Metric = Positive | Negative | Degenerate

data SMetric σ where
  SPositive :: SMetric 'Positive
  SNegative :: SMetric 'Negative
  SDegenerate :: SMetric 'Degenerate

data SSignature σs where
  SSNil :: SSignature SNil
  SSCons :: SMetric σ -> SSignature σs -> SSignature (σ :* σs)

infixr 9 :*

-- | Reflect a type-level 'Metric' back down to a value.
class KnownMetric (σ :: Metric) where
  metricVal :: SMetric σ

instance KnownMetric 'Positive where
  metricVal = SPositive

instance KnownMetric 'Negative where
  metricVal = SNegative

instance KnownMetric 'Degenerate where
  metricVal = SDegenerate

class KnownSignature (σs :: Signature) where
  signatureVal :: SSignature σs

instance KnownSignature SNil where
  signatureVal = SSNil

instance (KnownMetric σ, KnownSignature σs) => KnownSignature (σ :* σs) where
  signatureVal = SSCons metricVal signatureVal

type VGA1D = Positive :* SNil

type VGA2D = Positive :* VGA1D

type VGA3D = Positive :* VGA2D

type VGA4D = Positive :* VGA3D

type PGA1D = Degenerate :* VGA1D

type PGA2D = Degenerate :* VGA2D

type PGA3D = Degenerate :* VGA3D

type PGA4D = Degenerate :* VGA4D
