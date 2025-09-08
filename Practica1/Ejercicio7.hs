-- Patrones

fechaDia (d, _, _) = d
fechaMes (_, m, _) = m
fechaAnio (_, _, a) = a

quebrados (a,b) (c,d) 
    | a `div` b > c `div` d = (a,b)
    | otherwise = (c,d)

quebrado (a,b) = a `div` b

quebradoSigno(a,b) = let d = a `div` b in
    if d < 0 then '-' else '+' 

fechaMenor f1@(d1,m1,a1) f2@(d2,m2,a2) f3@(d3,m3,a3)
    | a1 < a2 && a1 < a3 = f1
    | a2 < a1 && a2 < a3 = f2
    | a3 < a1 && a3 < a2 = f3
    | a1 == a2 && a1 < a3 = if m1 < m2 then f1 else f2
    | a1 == a3 && a1 < a2 = if m1 < m3 then f1 else f3
    | a2 == a3 && a2 < a1 = if m2 < m3 then f2 else f3
    | m1 == m2 && m1 < m3 = if d1 < d2 then f1 else f2
    | m1 == m3 && m1 < m2 = if d1 < d3 then f1 else f3
    | m2 == m3 && m2 < m1 = if d2 < d3 then f2 else f3
    | otherwise = if d1 < d2 && d1 < d3 then f1 else if d2 < d1 && d2 < d3 then f2 else f3
    
horaMayor (h1,m1,s1) (h2,m2,s2)
    | h1 > h2 = (h1,m1,s1)
    | h2 > h1 = (h2,m2,s2)
    | m1 > m2 = (h1,m1,s1)
    | m2 > m1 = (h2,m2,s2)
    | s1 > s2 = (h1,m1,s1)
    | otherwise = (h2,m2,s2)

mayorInstante (f1,h1,m1,s1) (f2,h2,m2,s2)
    | fechaAnio f1 > fechaAnio f2 = (f1,h1,m1,s1)
    | fechaAnio f2 > fechaAnio f1 = (f2,h2,m2,s2)
    | fechaMes f1 > fechaMes f2 = (f1,h1,m1,s1)
    | fechaMes f2 > fechaMes f1 = (f2,h2,m2,s2)
    | fechaDia f1 > fechaDia f2 = (f1,h1,m1,s1)
    | fechaDia f2 > fechaDia f1 = (f2,h2,m2,s2)
    | h1 > h2 = (f1,h1,m1,s1)
    | h2 > h1 = (f2,h2,m2,s2)
    | m1 > m2 = (f1,h1,m1,s1)
    | m2 > m1 = (f2,h2,m2,s2)
    | s1 > s2 = (f1,h1,m1,s1)
    | otherwise = (f2,h2,m2,s2)

numSiguiente n = n + 1

quebradoQuebrados ((a,b),(c,d)) = (a `div` b) `div` (c `div` d)



