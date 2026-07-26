module Clifford.Util where

showSuper :: (Show s) => s -> String
showSuper = fmap toSuper . show

showSub :: (Show s) => s -> String
showSub = fmap toSub . show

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
toSuper '-' = '⁻'
toSuper '+' = '⁺'
toSuper ' ' = ' '
toSuper c = error $ "Can't superscript " <> show c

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
toSub '-' = '₋'
toSub '+' = '₊'
toSub ' ' = ' '
toSub c = error $ "Can't subscript " <> show c

-- Join a non-empty list of 'ShowS' with a separator.
joinS :: ShowS -> [ShowS] -> ShowS
joinS sep = foldr1 (\x y -> x . sep . y)
