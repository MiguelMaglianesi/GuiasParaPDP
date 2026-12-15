{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE RebindableSyntax #-}
{-# LANGUAGE FlexibleContexts #-}

import PdePreludat

type Num = Number
-- ejercicio 1 crear la funcion es esMultiploDeTres/1 que recibe un numero y devuelve un bool--
esMultiploDeTres :: Int -> Bool
esMultiploDeTres n = mod n 3 == 0
-- ejercicio 2 Definir la función esMultiploDe/2, que devuelve True si el segundo es múltiplo del primero--
esMultiploDe :: Int -> Int -> Bool
esMultiploDe n m = mod m n == 0
-- ejercicio 3 Definir la función cubo/1, devuelve el cubo de un número.--
cubo :: Num a => a -> a
cubo n = n * n * n
-- ejercicio 4 Definir la función area/2, devuelve el área de un rectángulo a partir de su base y su altura.--
area :: Int -> Int -> Int
area b h = b * h
-- ejercicio 5 Definir la función esBisiesto/1, indica si un año es bisiesto.--
esBisiesto :: Int -> Bool
esBisiesto anio = esMultiploDe 4 anio && (not (esMultiploDe 100 anio) || esMultiploDe 400 anio)
-- ejercicio 6 Definir la función celsiusToFahr/1, pasa una temperatura en grados Celsius a grados Fahrenheit.--
celsiusToFahr :: Fractional a => a -> a
celsiusToFahr c = (c * 9 / 5) + 32
-- ejercicio 7 Definir la función fahrToCelsius/1, la inversa de la anterior.--
fahrToCelsius :: Fractional a => a -> a
fahrToCelsius f = (f - 32) * 5 / 9
-- ejercicio 8 Definir la función haceFrioF/1, indica si una temperatura expresada en grados Fahrenheit es fría. Decimos que hace frío si la temperatura es menor a 8 grados Celsius. 
haceFrioF :: (Fractional a, Ord a) => a -> Bool
haceFrioF f = fahrToCelsius f < 8
-- ejercicio 9 Definir la función mcm/2 que devuelva el mínimo común múltiplo entre dos números, de acuerdo a esta fórmula. --
mcm :: Int -> Int -> Int
mcm a b = div (a * b) (gcd a b)
-- ejercicio 10 dispercion:Trabajamos con tres números que imaginamos como el nivel del río Paraná a la altura de Corrientes medido en tres días consecutivos; cada medición es un entero que representa una cantidad de cm.--
--a)dispersion, que toma los tres valores y devuelve la diferencia entre el más alto y el más bajo.--
dispersion :: Int -> Int -> Int -> Int
dispersion a b c = max a (max b c) - min a (min b c)
--b)diasParejos, diasLocos y diasNormales reciben los valores de los tres días. Se dice que son días parejos si la dispersión es chica, que son días locos si la dispersión es grande, y que son días normales si no son ni parejos ni locos. Una dispersión se considera chica si es de menos de 30 cm, y grande si es de más de un metro. 
diasParejos :: Int -> Int -> Int -> Bool
diasParejos a b c = dispersion a b c < 30
diasLocos :: Int -> Int -> Int -> Bool
diasLocos a b c = dispersion a b c > 100
diasNormales :: Int -> Int -> Int -> Bool
diasNormales a b c = not (diasParejos a b c || diasLocos a b c)
--En una plantación de pinos, de cada árbol se conoce la altura expresada en cm. El peso de un pino se puede calcular a partir de la altura así: 3 kg x cm hasta 3 metros, 2 kg x cm arriba de los 3 metros.--
--a) Definir la función pesoPino/1 que recibe la altura de un pino y devuelve su peso en kg.
pesoPino :: Int -> Int
pesoPino h = 3 * 300 + 2 * max 0 (h - 300)
--b) Definir la función esPesoUtil, recibe un peso en kg y devuelve True si un pino de ese peso le sirve a la fábrica, y False en caso contrario.--
esPesoUtil :: Int -> Bool
esPesoUtil p = p >= 400 && p <= 1000
--c) Definir la función sirvePino, recibe la altura de un pino y devuelve True si le sirve a la fábrica, y False en caso contrario.--
sirvePino :: Int -> Bool
sirvePino h = (esPesoUtil . pesoPino) h
--ejercicio 12 Implementar la función esCuadradoPerfecto/1, sin hacer operaciones con punto flotante.--
esCuadradoPerfecto n = esCuadradoPerfectoAux n 0 1
  where
    esCuadradoPerfectoAux n suma incremento
      | suma == n = True
      | suma > n = False
      | otherwise = esCuadradoPerfectoAux n (suma + incremento) (incremento + 2)