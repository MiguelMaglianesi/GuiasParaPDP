{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE RebindableSyntax #-}
{-# LANGUAGE FlexibleContexts #-}

import PdePreludat

type Num = Number

--Ejercicio 1: Definir las funciones fst3, snd3, trd3, que dada una tupla de 3 elementos devuelva el elemento correspondiente, p.ej. 
fst3 :: (a,b,c) -> a
fst3 (x,_,_) = x
snd3 :: (a,b,c) -> b
snd3 (_,y,_) = y
trd3 :: (a,b,c) -> c
trd3 (_,_,z) = z
--Ejercicio 2: Definir la función aplicar, que recibe como argumento una tupla de 2 elementos con funciones y un entero, me devuelve como resultado una tupla con el resultado de aplicar el elemento a cada una de la funciones
aplicar :: (Num -> Num, Num -> Num) -> Num -> (Num, Num)
aplicar (f1, f2) n = (f1 n, f2 n)
--Ejercicio 3: Definir la función cuentaBizarra, que recibe un par y: si el primer elemento es mayor al segundo devuelve la suma, si el segundo le lleva más de 10 al primero devuelve la resta 2do – 1ro, y si el segundo es más grande que el 1ro pero no llega a llevarle 10, devuelve el producto.--
cuentaBizarra :: (Num, Num) -> Num
cuentaBizarra (x, y)
    | x > y = x + y
    | y - x > 10 = y - x
    | otherwise = x * y
--Ejercicio 4: Representamos las notas que se sacó un alumno en dos parciales mediante un par (nota1,nota2)
--a) Definir la función esNotaBochazo, recibe un número y devuelve True si no llega a 6, False en caso contrario. No vale usar guardas. 
esNotaBochazo :: Num -> Bool
esNotaBochazo nota = nota < 6
--b) Definir la función aprobo, recibe un par e indica si una persona que se sacó esas notas aprueba. Usar esNotaBochazo.
aprobo :: (Num, Num) -> Bool
aprobo (nota1, nota2) = not (esNotaBochazo nota1 || esNotaBochazo nota2)
--c) Definir la función promociono, que indica si promocionó, para eso tiene las dos notas tienen que sumar al menos 15 y además haberse sacado al menos 7 en cada parcial. 
promociono :: (Num, Num) -> Bool
promociono (nota1, nota2) = (nota1 + nota2 >= 15) && (nota1 >= 7) && (nota2 >= 7)
--d) Escribir una consulta que dado un par indica si aprobó el primer parcial, usando esNotaBochazo y composición. La consulta tiene que tener esta forma
aproboPrimerParcial :: (Num, Num) -> Bool
aproboPrimerParcial = not . esNotaBochazo . fst
--Ejercicio 5: Siguiendo con el dominio del ejercicio anterior, tenemos ahora dos parciales con dos recuperatorios, lo representamos mediante un par de pares ((parc1,parc2),(recup1,recup2)). 
--a) Definir la función notasFinales que recibe un par de pares y devuelve el par que corresponde a las notas finales del alumno para el 1er y el 2do parcial
notasFinales :: ((Num, Num), (Num, Num)) -> (Num, Num)
notasFinales ((parc1, parc2), (recup1, recup2)) = (max parc1 recup1, max parc2 recup2)
--b) Escribir la consulta que indica si un alumno cuyas notas son ((2,7),(6,-1)) recursa o no. O sea, la respuesta debe ser True si recursa, y False si no recursa. Usar las funciones definidas en este point y el anterior, y composición. La consulta debe tener esta forma:
recursa :: ((Num, Num), (Num, Num)) -> Bool
recursa = not . aprobo . notasFinales
--c) Escribir la consulta que indica si un alumno cuyas notas son ((2,7),(6,-1)) recuperó el primer parcial. Usar composición. La consulta debe tener esta forma:
recuperoPrimerParcial :: ((Num, Num), (Num, Num)) -> Bool
recuperoPrimerParcial = (>=0) . fst . snd
--d) Definir la función recuperoDeGusto que dado el par de pares que representa a un alumno, devuelve True si el alumno, pudiendo promocionar con los parciales (o sea sin recup.), igual rindió al menos un recup. Vale definir funciones auxiliares. Hacer una definición que no use pattern matching, en las eventuales funciones auxiliares tampoco; o sea, manejarse siempre con fst y snd.
recuperoDeGusto :: ((Num, Num), (Num, Num)) -> Bool
recuperoDeGusto notas = ((promociono . fst) notas) && (recuperoPrimerParcial notas || recuperoSegundoParcial notas)
recuperoSegundoParcial :: ((Num, Num), (Num, Num)) -> Bool
recuperoSegundoParcial = (>=0) . snd . snd
--Ejercicio 6: Definir la función esMayorDeEdad, que dada una tupla de 2 elementos (persona, edad) me devuelva True si es mayor de 21 años y False en caso contrario.
esMayorDeEdad :: (String, Num) -> Bool
esMayorDeEdad = (> 21) . snd
--Ejercicio 7: Definir la función calcular, que recibe una tupla de 2 elementos, si el primer elemento es par lo duplica, sino lo deja como está y con el segundo elemento en caso de ser impar le suma 1 y si no deja esté último como esta. 
calcular :: (Num, Num) -> (Num, Num)
calcular tupla = ((duplicarPar . fst) tupla, (incrementarImpar . snd) tupla)

duplicarPar numero
    | even numero = doble numero
    | otherwise = numero

incrementarImpar numero
    | odd numero = siguiente numero
    | otherwise = numero
siguiente :: Num -> Num
siguiente = (+1)
doble :: Num -> Num
doble = (*2)