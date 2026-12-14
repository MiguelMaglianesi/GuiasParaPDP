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
-- ejercicio 6 Definir la función celsiusToFahr/1, pasa una temperatura en grados Celsius a grados Fahrenheit.--
celsiusToFahr :: Num -> Num
celsiusToFahr c = (c * 9 / 5) + 32
-- ejercicio 7 Definir la función fahrToCelsius/1, la inversa de la anterior.--
fahrToCelsius :: Num -> Num
fahrToCelsius f 
    |celsiusToFahr c == f = c
    |otherwise = undefined
-- ejercicio 8 Definir la función haceFrioF/1, indica si una temperatura expresada en grados Fahrenheit es fría. Decimos que hace frío si la temperatura es menor a 8 grados Celsius. 
haceFrioF :: Num -> Bool
haceFrioF f = fahrToCelsius f < 8