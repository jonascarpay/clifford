module Clifford.Util where

toSuper :: Char -> Char
toSuper '0' = '⁰'
toSuper '1' = '¹'
toSuper '2' = '²'
toSuper '3' = '³'
toSuper '4' = '⁴'
toSuper '5' = '⁵'
toSuper '6' = '⁶'
toSuper '7' = '⁷'
toSuper '8' = '⁸'
toSuper '9' = '⁹'
toSuper c = c

toSub :: Char -> Char
toSub '0' = '₀'
toSub '1' = '₁'
toSub '2' = '₂'
toSub '3' = '₃'
toSub '4' = '₄'
toSub '5' = '₅'
toSub '6' = '₆'
toSub '7' = '₇'
toSub '8' = '₈'
toSub '9' = '₉'
toSub c = c

-- Join a non-empty list of 'ShowS' with a separator.
joinS :: ShowS -> [ShowS] -> ShowS
joinS sep = foldr1 (\x y -> x . sep . y)
