{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module ExprSpec (spec) where

import Clifford.Expr
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck

type Var = Char

esimplify :: (Eq s, Num s) => Expr s a -> Expr s a
esimplify (Scalar n) = escalar n
esimplify (Var a) = evar a
esimplify (Scale s e) = escale s (esimplify e)
esimplify (Sum es) = esum (esimplify <$> es)
esimplify (Prod es) = eprod (esimplify <$> es)
esimplify (Pow e n) = epow (esimplify e) n

ecanonical :: (Eq s, Num s) => Expr s a -> Bool
ecanonical (Var _) = True
ecanonical (Scale s e) = case s of
  0 -> False
  1 -> False
  _ -> case e of
    Scale _ _ -> False
    Scalar _ -> False
    _ -> ecanonical e
ecanonical (Pow e n) = case e of
  Pow _ _ -> False
  Scalar _ -> False
  Scale _ _ -> False
  _ -> n > 1 && ecanonical e
ecanonical (Scalar _) = True
ecanonical (Sum es) = case es of
  eh : et@(_ : _) ->
    and
      [ all (\case Sum _ -> False; _ -> True) es,
        all (\case Scalar _ -> False; _ -> True) et,
        case eh of Scalar 0 -> False; _ -> True,
        all ecanonical es
      ]
  _ -> False
ecanonical (Prod es) = case es of
  _ : _ : _ ->
    and
      [ all (\case Prod _ -> False; Scale _ _ -> False; Scalar _ -> False; _ -> True) es,
        all ecanonical es
      ]
  _ -> False

genExpr :: Gen (Expr Integer Var)
genExpr = sized go
  where
    go n
      | n <= 1 = leaf
      | otherwise =
          frequency
            [ (2, leaf),
              (1, Scale <$> choose (-4, 4) <*> go (n - 1)),
              (2, Sum <$> gos n),
              (2, Prod <$> gos n),
              (1, Pow <$> go (n `div` 2) <*> choose (0, 3))
            ]
    gos n = do
      k <- choose (0, 3)
      vectorOf k (go (n `div` max 1 k))
    leaf =
      oneof
        [ Scalar <$> choose (-4, 4),
          Var <$> elements "xyz"
        ]

shrinkExpr :: (Arbitrary s) => Expr s Var -> [Expr s Var]
shrinkExpr (Scalar n) = Scalar <$> shrink n
shrinkExpr (Var _) = []
shrinkExpr (Scale s e) = e : [Scale s' e | s' <- shrink s] <> [Scale s e' | e' <- shrinkExpr e]
shrinkExpr (Sum es) = es <> (Sum <$> shrinkList shrinkExpr es)
shrinkExpr (Prod es) = es <> (Prod <$> shrinkList shrinkExpr es)
shrinkExpr (Pow e n) = e : [Pow e' n | e' <- shrinkExpr e] <> [Pow e n' | n' <- shrink n, n' >= 0]

forExpr :: (Testable prop) => (Expr Integer Var -> prop) -> Property
forExpr = forAllShrink genExpr shrinkExpr

spec :: Spec
spec = do
  describe "Num normalization" $ do
    let itExpr :: String -> Expr Int String -> Expr Int String -> Spec
        itExpr str expc got = it str (shouldBe expc got)
    itExpr "multiplication is prod" ("a" * "b") (Prod [Var "a", Var "b"])
    itExpr "post-multiplication by a scalar is scaling" ("a" * 3) (Scale 3 (Var "a"))
    itExpr "pre-multiplication by a scalar is scaling" (3 * "a") (Scale 3 (Var "a"))
    itExpr "evaluates arithmetic" ((1 + 2) * (3 - 4)) (Scalar (-3))
  describe "esimplify" $ do
    prop "is idempotent" $ forExpr $ \e ->
      esimplify (esimplify e) === esimplify e
    prop "preserves the value of the expression" $ forExpr $ \e ->
      eevaluate env (esimplify e) === eevaluate env e
    prop "simplify produces a canonical expression" $ forExpr $ \e ->
      ecanonical (esimplify e)
    prop "ecanonical implies esimplify fixpoint" $ forExpr $ \e ->
      ecanonical e ==> esimplify e === e
  where
    env :: Var -> Integer
    env 'x' = 2
    env 'y' = 3
    env _ = 5
