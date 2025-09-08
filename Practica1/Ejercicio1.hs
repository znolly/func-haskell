area x = x*x

areaRect x y = x*y
periRect x y = 2*x+2*y

mayor x y = x>y
mult2 x = x `mod` 2 == 0
mult2y3 x = even x && x `mod` 3 == 0
pot3 x = x^3
pot4 x = x^4
pot8 x = x^8
pot10 x = x^10
pot32 x = x^32
funOrd :: (Ord a) => a -> a -> (a -> a -> Bool) -> Bool
funOrd x y f = f x y
