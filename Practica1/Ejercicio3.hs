import System.Win32 (xBUTTON1)
-- guards: Distinción de casos

num2 n1 n2
    | n1 >= n2 = n1
    | otherwise = n2

num4v2 n1 n2 n3 n4 = num2 (num2 n1 n2) (num2 n3 n4)
num4 n1 n2 n3 n4
    | n1 >= n2 && n1 >= n3 && n1 >= n4 = n1
    | n2 >= n1 && n2 >= n3 && n2 >= n4 = n2
    | n3 >= n1 && n3 >= n2 && n3 >= n4 = n3
    | otherwise                          = n4

nota n 
    | n >= 51 = "aprobado"
    |otherwise = "reprobado"

notaVal n 
    | n >= 90 && n <= 100 = "Excelente"
    | n >= 70 && n <= 89 = "Bien"
    | n >= 51 && n <= 69 = "Regular"
    | n >= 0 && n <= 50 = "Mal"
    | otherwise = "Nota no valida"

calif p1 p2 ef si
    | (p1 + p2) / 2 >= 51 || ef > 51 = "aprobado"
    | (p1 + p2) / 2 > 23 && si >= 51 = "aprobado"
    | (p1 + p2) / 2 < 51 && ef < 51  = "reprobado"
    | otherwise                      = "abandono"

num16 n1 n2 n3 n4 n5 n6 n7 n8 n9 n10 n11 n12 n13 n14 n15 n16 =
    num4 (num4 n1 n2 n3 n4) (num4 n5 n6 n7 n8) (num4 n9 n10 n11 n12) (num4 n13 n14 n15 n16)

quebrado x
    | x > 1 = True
    | otherwise = False

fechaMayor (d1, m1, a1) (d2, m2, a2)
    | a1 > a2 = (d1, m1, a1)
    | a1 < a2 = (d2, m2, a2)
    | m1 > m2 = (d1, m1, a1)
    | m1 < m2 = (d2, m2, a2)
    | d1 > d2 = (d1, m1, a1)
    | otherwise = (d2, m2, a2)

fechaAnos (_, _, a1) (_, _, a2)
    | a1 > a2 = a1-a2
    | otherwise = a2-a1

fechaMeses f1@(_, m1, _) f2@(_, m2, _)
    | m1 > m2 = m1-m2 + fechaAnos f1 f2 *12
    | otherwise = m2-m1 + fechaAnos f1 f2 *12

fechaDias f1@(d1, _, _) f2@(_, m2, _)
    | d1 > m2 = d1-m2 + fechaAnos f1 f2 *365 + fechaMeses f1 f2 *30
    | otherwise = m2-d1 + fechaAnos f1 f2 *365 + fechaMeses f1 f2 *30

diasMes :: Int -> Int -> Int
diasMes mes anio
    | mes == 2 = if bisiesto anio then 29 else 28
    | mes `elem` [4, 6, 9, 11] = 30
    | otherwise = 31

bisiesto :: Int -> Bool
bisiesto anio = (anio `mod` 4 == 0 && anio `mod` 100 /= 0) || (anio `mod` 400 == 0)

diferenciaFechas :: (Int, Int, Int) -> (Int, Int, Int) -> (Int, Int, Int)
diferenciaFechas (d1, m1, a1) (d2, m2, a2)
    | (d1, m1, a1) > (d2, m2, a2) = diferenciaFechas (d2, m2, a2) (d1, m1, a1)
    | otherwise =
        let
            (dy, mm, aa) = if d2 < d1
                then
                    let m2' = m2 - 1
                        d2' = d2 + diasMes (if m2 == 1 then 12 else m2 - 1) (if m2 == 1 then a2 - 1 else a2)
                    in diferenciaFechas (d1, m1, a1) (d2', m2', a2)
                else if m2 < m1
                    then
                        let a2' = a2 - 1
                            m2' = m2 + 12
                        in diferenciaFechas (d1, m1, a1) (d2, m2', a2')
                    else (d2 - d1, m2 - m1, a2 - a1)
        in (aa, mm, dy)

instante (f, h) = (f,h+1)


