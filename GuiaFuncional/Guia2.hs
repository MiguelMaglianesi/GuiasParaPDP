{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE RebindableSyntax #-}
{-# LANGUAGE FlexibleContexts #-}

import PdePreludat

type Num = Number
--Ejercicio 1 Definir una función siguiente, que al invocarla con un número cualquiera me devuelve el resultado de sumar a ese número el 1.--
siguiente :: Num -> Num
siguiente = (+1)
--Definir la función mitad que al invocarla con un número cualquiera me devuelve la mitad de dicho número.--
mitad :: Num -> Num
mitad = (/2)
--Definir una función inversa, que invocando a la función con un número cualquiera me devuelva su inversa.--
inversa :: Num -> Num
inversa = (1/)
--Definir una función triple, que al invocarla con un número cualquiera me devuelva el triple de dicho número.--
triple :: Num -> Num
triple = (*3)
--Definir una función esNumeroPositivo, que invocando a la función con un número cualquiera me devuelva true si el número es positivo y false en caso contrario.--
esNumeroPositivo :: Num -> Bool
esNumeroPositivo = (>0)
----