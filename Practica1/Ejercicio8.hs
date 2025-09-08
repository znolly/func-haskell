area = \x -> x*x
areaRect = \x -> \y -> x*y
periRect = \x y -> 2*x+2*y
mayorv1 :: Ord a => a -> a -> Bool
mayorv1 = \x -> \y -> x>y
mult2 = \x -> x `mod` 2 == 0
mult2y3 = \x -> even x && x `mod` 3 == 0
pot3 = \x -> x^3
pot4 = \x -> x^4
pot8 = \x -> x^8
pot10 = \x -> x^10
pot32 = \x -> x^32
funOrd :: (Ord a) => a -> a -> (a -> a -> Bool) -> Bool
funOrd = \x -> \y -> \f -> f x y

divisible = \x y -> if (x `mod` y) == 0
                    then "Son divisibles"
                    else "No son divisibles"

mayor :: Ord a => a -> a -> a
mayor = \x y -> if x > y
            then x
            else y

mayor3:: Ord a => a -> a -> a -> a
mayor3 = \x y z -> mayor (mayor x y) z

mayor4:: Ord a => a -> a -> a -> a -> a
mayor4 = \a b c d -> mayor (mayor a b) (mayor c d)

-- No puedes usar guardas dentro de una funcion lambda
{-
calif = \p1 -> \p2 -> \ef -> \si ->
    | (p1 + p2) / 2 >= 51 || ef > 51 = "aprobado"
    | (p1 + p2) / 2 > 23 && si >= 51 = "aprobado"
    | (p1 + p2) / 2 < 51 && ef < 51  = "reprobado"
    | otherwise                      = "abandono"
-}

fechaMayor2::(Ord a) => (a, a, a) -> (a, a, a) -> (a, a, a)
fechaMayor2 = \f1@(d1,m1,a1) f2@(d2,m2,a2) -> 
    if a1 > a2 then f1
    else if a1 < a2 then f2
    else if m1 > m2 then f1
    else if m1 < m2 then f2
    else if d1 > d2 then f1
    else f2


