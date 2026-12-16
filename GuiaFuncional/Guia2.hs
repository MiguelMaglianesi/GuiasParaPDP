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
--Resolver la función del ejercicio 2 de la guía anterior esMultiploDe/2, utilizando aplicación parcial y composición.--
esMultiploDe :: Num -> Num -> Bool
esMultiploDe n = (== 0) . (`mod` n)
--Resolver la función del ejercicio 5 de la guía anterior esBisiesto/1, utilizando aplicación parcial y composición.--
esBisiesto :: Num -> Bool
esBisiesto anio = esMultiploDe 400 anio || (esMultiploDe 4 anio && (not . esMultiploDe 100) anio)