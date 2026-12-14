-- ejercicio 1 crear la funcion es esMultiploDeTres/1 que recibe un numero y devuelve un bool--
esMultiploDeTres :: Int -> Bool
esMultiploDeTres n = mod n 3 == 0
-- ejercicio 2 Definir la función esMultiploDe/2, que devuelve True si el segundo es múltiplo del primero--
esMultiploDe :: Int -> Int -> Bool
esMultiploDe n m = mod m n == 0
-- ejercicio 3 Definir la función cubo/1, devuelve el cubo de un número.--
cubo :: Num -> Num
cubo n = n * n * n
-- ejercicio 4 Definir la función area/2, devuelve el área de un rectángulo a partir de su base y su altura.--
area :: Int -> Int -> Int
area b h = b * h
-- ejercicio 5 Definir la función esBisiesto/1, indica si un año es bisiesto.--
esBisiesto :: Int -> Bool
esBisiesto anio = esMultiploDe 4 anio && (not (esMultiploDe 100 anio) || esMultiploDe 400 anio)
