{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | Tooling for rendering a sum of signed products.
module Clifford.Notation
  ( Notation (..),
    foldTerms,
    PShowS,
    infixlS,
    unicodeMath,
    ringFold,
  )
where

import Clifford.Util (showSuper)

-- | `ShowS` with precedence
type PShowS = Int -> ShowS

-- | Render a left-associative infix operator of precedence @p@.
infixlS :: Int -> String -> PShowS -> PShowS -> PShowS
infixlS p op l r d = showParen (d > p) $ l p . showString op . r (p + 1)

-- | An interperter/folder for a sum of signed products.
-- This is the set of operations required to render render a polynomial or multivector in a variety of notations.
--
-- The promises by the caller are documented on the individual record fields.
data Notation coeff var a = Notation
  { -- | The empty polynomial.
    zero :: a,
    -- | Never 0, only a unit for a bare scalar, only negative if flipNegative was unable to make it positive.
    coeff :: coeff -> a,
    -- | A variable raised to a positive power.
    var :: var -> Int -> a,
    -- | Negate a leading term. The argument will only ever be the return value of `flipNegative`.
    neg :: a -> a,
    -- | left-associative minus. The second argument will only ever be the return value of `flipNegative`.
    lminus :: a -> a -> a,
    -- | left-associative plus
    lplus :: a -> a -> a,
    -- | left-associative mul
    lmul :: a -> a -> a,
    -- | Flip the sign of a negative coefficient. If this returns a `Just`, it will be passed to either `neg` or `lminus`.
    flipNegative :: coeff -> Maybe coeff,
    -- | Whether a coefficient is the multiplicative identity, and can therefore be omitted in a product.
    isUnit :: coeff -> Bool
  }

-- | Fold a list of terms using the given @Notation@, left-associatively.
foldTerms :: Notation coeff var a -> (coeff -> vs -> a) -> [(coeff, vs)] -> a
foldTerms (Notation {..}) positiveTerm ts0 = case ts0 of
  [] -> zero
  t : ts -> go (leadingTerm t) ts
  where
    leadingTerm (c, vs) = case flipNegative c of
      Just c' -> neg $ positiveTerm c' vs
      Nothing -> positiveTerm c vs

    go acc [] = acc
    go acc ((c, vs) : ts) =
      go
        ( case flipNegative c of
            Just c' -> acc `lminus` positiveTerm c' vs
            Nothing -> acc `lplus` positiveTerm c vs
        )
        ts

-- | Render using unicode math.
-- This is what the default @Show@ instances use.
--
-- Precedences follow the corresponding Haskell operators.
unicodeMath :: (Show coeff, Num coeff, Ord coeff) => (var -> PShowS) -> Notation coeff var PShowS
unicodeMath var' = (Notation {..})
  where
    flipNegative c
      | c < 0 = Just (negate c)
      | otherwise = Nothing
    isUnit = (== 1)
    zero _ = showString "0"
    coeff = flip showsPrec
    -- A variable is always an atom here, so it is rendered at function-argument
    -- precedence: multiplication is juxtaposition, which is indistinguishable
    -- from application, so a `Show` that renders as `Con a b` has to bracket
    -- itself or `Con a b e₀` reads as a three-argument application.
    var v 1 _ = var' v 11
    var v p d = showParen (d > 8) $ var' v 11 . showString (showSuper p)
    neg t d = showParen (d > 6) $ showChar '-' . t 7
    lminus = infixlS 6 " - "
    lplus = infixlS 6 " + "
    lmul = infixlS 7 " "

-- | Evaluate using the normal `Num` operators, with the ring axioms subsuming isUnit and flipNegative.
ringFold :: (Num a) => (coeff -> a) -> (var -> a) -> Notation coeff var a
ringFold coeff var' =
  Notation
    { zero = 0,
      var = \a p -> var' a ^ p,
      coeff = coeff,
      lplus = (+),
      lmul = (*),
      lminus = (-),
      neg = negate,
      isUnit = const False,
      flipNegative = const Nothing
    }
