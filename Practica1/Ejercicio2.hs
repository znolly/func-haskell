divisible x y = if (x `mod` y) == 0
                    then "Son divisibles"
                    else "No son divisibles"

mayor x y = if x > y
            then x
            else y

mayor3 x y z = mayor (mayor x y) z

mayor4 a b c d = mayor (mayor a b) (mayor c d)

calif p1 p2 ef si
    | (p1 + p2) / 2 >= 51 || ef > 51 = "aprobado"
    | (p1 + p2) / 2 > 23 && si >= 51 = "aprobado"
    | (p1 + p2) / 2 < 51 && ef < 51  = "reprobado"
    | otherwise                      = "abandono"


fechaMayor2 f1@(d1,m1,a1) f2@(d2,m2,a2) = 
    if a1 > a2 then f1
    else if a1 < a2 then f2
    else if m1 > m2 then f1
    else if m1 < m2 then f2
    else if d1 > d2 then f1
    else f2
    

{-
import Data.time
fechaMayor2 f1 f2
    | f1 > f2 = f1
    | otherwise = f2
    -}
