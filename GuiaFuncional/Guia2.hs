{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE RebindableSyntax #-}
{-# LANGUAGE FlexibleContexts #-}

import PdePreludat

type Num = Number
--Aplicacón parcial--
--Ejercicio 1 Definir una función siguiente, que al invocarla con un número cualquiera me devuelve el resultado de sumar a ese número el 1.--
siguiente :: Num -> Num
siguiente = (+1)
--Ejercicio 2: Definir la función mitad que al invocarla con un número cualquiera me devuelve la mitad de dicho número.--
mitad :: Num -> Num
mitad = (/2)
--Ejercicio 3: Definir una función inversa, que invocando a la función con un número cualquiera me devuelva su inversa.--
inversa :: Num -> Num
inversa = (1/)
--Ejercicio 4: Definir una función triple, que al invocarla con un número cualquiera me devuelva el triple de dicho número.--
triple :: Num -> Num
triple = (*3)
--Ejercicio 5: Definir una función esNumeroPositivo, que invocando a la función con un número cualquiera me devuelva true si el número es positivo y false en caso contrario.--
esNumeroPositivo :: Num -> Bool
esNumeroPositivo = (>0)
--Composición de funciones--
--Ejercicio 6: Resolver la función del ejercicio 2 de la guía anterior esMultiploDe/2, utilizando aplicación parcial y composición.--
esMultiploDe :: Num -> Num -> Bool
esMultiploDe n = (== 0) . (`mod` n)
--Ejercicio 7: Resolver la función del ejercicio 5 de la guía anterior esBisiesto/1, utilizando aplicación parcial y composición.--
esBisiesto :: Num -> Bool
esBisiesto anio = esMultiploDe 400 anio || (esMultiploDe 4 anio && (not . esMultiploDe 100) anio)
--Ejercicio 8: Resolver la función inversaRaizCuadrada/1, que da un número n devolver la inversa su raíz cuadrada.--
inversaRaizCuadrada :: Num -> Num
inversaRaizCuadrada = inversa . sqrt
--Ejercicio 9: Definir una función incrementMCuadradoN, que invocándola con 2 números m y n, incrementa un valor m al cuadrado de n.--
incrementMCuadradoN :: Num -> Num -> Num
incrementMCuadradoN m = (+m) . (^2)
--Ejercicio 10: Definir una función esResultadoPar/2, que invocándola con número n y otro m, devuelve true si el resultado de elevar n a m es par.--
esResultadoPar :: Num -> Num -> Bool
esResultadoPar n = even . (n^) 