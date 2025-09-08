-- Case

vocal a = case a of
    'a' -> 'e'
    'e' -> 'i'
    'i' -> 'o'
    'o' -> 'u'
    'u' -> 'a'

digilit n = case n of
    0 -> "cero"
    1 -> "uno"
    2 -> "dos"
    3 -> "tres"
    4 -> "cuatro"
    5 -> "cinco"
    6 -> "seis"
    7 -> "siete"
    8 -> "ocho"
    9 -> "nueve"
    _ -> "no es un digito"

miAnd n m = case n of
    True -> case m of
        True -> True
        False -> False
    False -> False

miOr n m = case n of
    True -> True
    False -> case m of
        True -> True
        False -> False

miXor n m = case n of
    True -> case m of
        True -> False
        False -> True
    False -> case m of
        True -> True
        False -> False

mi n m op = case op of
    "and" -> miAnd n m
    "or" -> miOr n m
    "xor" -> miXor n m
    _ -> error "operacion no valida"

ddlit n = case n of
    10 -> "diez"
    11 -> "once"
    12 -> "doce"
    13 -> "trece"
    14 -> "catorce"
    15 -> "quince"
    16 -> "dieciseis"
    17 -> "diecisiete"
    18 -> "dieciocho"
    19 -> "diecinueve"
    20 -> "veinte"
    21 -> "veintiuno"
    22 -> "veintidos"
    23 -> "veintitres"
    _ -> "no es un digito doble"

tdlit n = case n of
    100 -> "cien"
    200 -> "doscientos"
    300 -> "trescientos"
    400 -> "cuatrocientos"
    500 -> "quinientos"
    600 -> "seiscientos"
    700 -> "setecientos"
    800 -> "ochocientos"
    900 -> "novecientos"
    _ -> "no es un digito triple"

menor2 a b = case a < b of
    True -> a
    False -> b

menor6 a b c d e f = menor2 (menor2 a b) (menor2 (menor2 c d) (menor2 e f))

suma a b c = case a+b+c of
    x | x < 20 && x > 10 -> "Sumatoria mayor"
    x | x < 10 -> "Sumatoria menor"
    _ -> "Vacio"

promedio a b c = case (a+b+c) `div` 3 of
    x | x >= 90 && x <= 100 -> "Excelente"
    x | x >= 70 && x <= 89 -> "Bien"
    x | x >= 51 && x <= 69 -> "Regular"
    x | x < 51 && x >= 0 -> "Mal"
    _ -> "Nota no valida"

