-- Definiciones locales

menor6 a b c d e f = menor2 (menor2 a b) (menor2 (menor2 c d) (menor2 e f)) where
    menor2 x y = if x < y then x else y

suma a b c = 
    let sum = a + b + c
    in
        if sum < 20 && sum > 10 then "Sumatoria mayor"
        else if sum < 10 then "Sumatoria menor"
        else "Vacio"
promedio n1 n2 n3 
    | x >= 90 && x <= 100 = "Excelente"
    | x >= 70 && x <= 89 = "Bien"
    | x >= 51 && x <= 69 = "Regular"
    | x < 51 && x >= 0 = "Mal"
    where x = (n1 + n2 + n3) `div` 3

-- inventar 3 ejercicios que muestren la utilidad de las definiciones locales
-- Ejercicio 1: Calcular el máximo de cuatro números usando una función local
maximo4 a b c d = max2 (max2 a b) (max2 c d)
    where
        max2 x y = if x > y then x else y

-- Ejercicio 2: Determinar si un número es par o impar usando una función local
paridad n = esPar n
    where
        esPar x = if x `mod` 2 == 0 then "Par" else "Impar"

-- Ejercicio 3: Calcular el área de un triángulo usando una función local para la base y la altura
areaTriangulo x1 y1 x2 y2 x3 y3 = base * altura / 2
    where
        base = sqrt ((x2 - x1)^2 + (y2 - y1)^2)
        altura = abs (y3 - y1)

