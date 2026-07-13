{-# LANGUAGE DataKinds #-}

-- | The type-level description of a Clifford algebra: an ordered list of
--   generators, each tagged with the sign of its square (its /metric/).
module Clifford.Signature
  ( Signature (..),
    Metric (..),
    KnownMetric (..),
  )
where

-- | A signature is a type-level list of 'Metric's.
data Signature = SNil | Metric :* Signature

infixr 9 :*

-- | The square of a generator: @+1@, @-1@, or @0@.
data Metric = Positive | Negative | Degenerate

-- | Reflect a type-level 'Metric' back down to a value.
class KnownMetric (σ :: Metric) where
  metricVal :: p σ -> Metric

instance KnownMetric 'Positive where
  metricVal _ = Positive

instance KnownMetric 'Negative where
  metricVal _ = Negative

instance KnownMetric 'Degenerate where
  metricVal _ = Degenerate
