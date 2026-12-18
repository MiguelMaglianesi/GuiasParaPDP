{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE RebindableSyntax #-}
{-# LANGUAGE FlexibleContexts #-}

import PdePreludat

type Num = Number
--Funciones que se pueden utilizar
esMultiploDe :: Num -> Num -> Bool
esMultiploDe n m = mod m n == 0
divideA ::  Num -> Num -> Bool
divideA n = (`esMultiploDe` n)
cuadrado :: Num -> Num
cuadrado n = n * n
cubo :: Num -> Num
cubo n = n * n * n
celsiusToFahr :: Num -> Num
celsiusToFahr c = (c * 9 / 5) + 32
fahrToCelsius :: Num -> Num
fahrToCelsius f = (f - 32) * 5 / 9
pesoPino :: Num -> Num
pesoPino h = 3 * 300 + 2 * max 0 (h - 300)
siguiente :: Num -> Num
siguiente = (+1)
mitad :: Num -> Num
mitad = (/2)
inversa :: Num -> Num
inversa = (1/)
triple :: Num -> Num
triple = (*3)
inversaRaizCuadrada :: Num -> Num
inversaRaizCuadrada = inversa . sqrt
doble :: Num -> Num
doble = (*2)
promedio :: [Num] -> Num
promedio lista = (sum $ lista) / (length $ lista)
--LISTAS--
--Ejercicio 1: Definir una funcion que sume una lista de numeros
sumaLista :: [Num] -> Num
sumaLista = sum
--Ejercicio 2: Durante un entrenamiento físico de una hora, cada 10 minutos de entrenamiento se tomóo la frecuencia cardíaca de uno de los participantes obteniéndose un total de 7 muestras que son las siguientes:
--Comienza con un frecuencia de 80 min 0. 
--A los 10 min la frecuencia alcanza los 100 
--A los 20 min la frecuencia es de 120, 
--A los 30 min la frecuencia es de 128
--A los 40 min la frecuencia es de 130, …etc.. 
--A los 60 min la frecuencia es de 125 frecuenciaCardiaca es un función constante. 
frecuenciaCardiaca :: [Num]
frecuenciaCardiaca = [80, 100, 120, 128, 130, 123, 125]
--a) Definir la función promedioFrecuenciaCardiaca, que devuelve el promedio de la frecuencia cardíaca.
promedioFrecuenciaCardiaca :: Num
promedioFrecuenciaCardiaca = promedio frecuenciaCardiaca
--b) Definir la función frecuenciaCardiacaMinuto/1, que recibe m que es el minuto en el cual quiero conocer la frecuencia cardíaca, m puede ser a los 10, 20, 30 ,40,..hasta 60.
frecuenciaCardiacaMinuto :: Num -> Num
frecuenciaCardiacaMinuto m = frecuenciaCardiaca !! indicePorMinuto m
indicePorMinuto :: Num -> Num
indicePorMinuto = (max 6) . (`div` 10)
--c) Definir la función frecuenciasHastaMomento/1, devuelve el total de frecuencias que se obtuvieron hasta el minuto m. 
frecuenciasHastaMomento :: Num -> [Num]
frecuenciasHastaMomento m = take (siguiente (indicePorMinuto m)) frecuenciaCardiaca
--Ejercicio 3: Definir la función esCapicua/1, si data una lista de listas, me devuelve si la concatenación de las sublistas es una lista capicua.
esCapicua :: Eq a => [[a]] -> Bool
esCapicua listaDeListas = (concat listaDeListas) == ((reverse . concat) listaDeListas)
--Ejercicio 4: Se tiene información detallada de la duración en minutos de las llamadas que se llevaron a cabo en un período determinado, discriminadas en horario normal y horario reducido. 
duracionLlamadas :: ((String,[Num]),(String,[Num]))
duracionLlamadas = (("horarioReducido",[20,10,25,15]),("horarioNormal",[10,5,8,2,9,10]))
--Función Auxiliar que voy a utilzar:
compararHorarios :: ([Num] -> Num) -> String
compararHorarios criterio
    | (criterio . snd . fst $ duracionLlamadas) > (criterio . snd . snd $ duracionLlamadas) = fst . fst $ duracionLlamadas
    | otherwise = fst . snd $ duracionLlamadas
--a) Definir la función cuandoHabloMasMinutos, devuelve en que horario se habló más cantidad de minutos, en el de tarifa normal o en el reducido.
cuandoHabloMasMinutos :: String
cuandoHabloMasMinutos = compararHorarios sum
--b) Definir la función cuandoHizoMasLlamadas, devuelve en que franja horaria realizó más cantidad de llamadas, en el de tarifa normal o en el reducido. 
cuandoHizoMasLlamadas :: String
cuandoHizoMasLlamadas = compararHorarios length
--ORDEN SUPERIOR--
--Ejercicio 1: Definir la función existsAny/2, que dadas una función booleana y una tupla de tres elementos devuelve True si existe algún elemento de la tupla que haga verdadera la función. 
existsAny :: (a -> Bool) -> (a, a, a) -> Bool
existsAny f (a,b,c) = f a || f b || f c
--Ejercicio 2: Definir la función mejor/3, que recibe dos funciones y un número, y devuelve el resultado de la función que dé un valor más alto.
mejor :: (Num -> Num) -> (Num -> Num) -> Num -> Num
mejor f g n = max (f n) (g n)
--Ejercicio 3: Definir la función aplicarPar/2, que recibe una función y un par, y devuelve el par que resulta de aplicar la función a los elementos del par.
aplicarPar :: (a -> b) -> (a, a) -> (b, b)
aplicarPar f (a, b) = (f a, f b)
--Ejercicio 4: Definir la función parDeFns/3, que recibe dos funciones y un valor, y devuelve un par ordenado que es el resultado de aplicar las dos funciones al valor.
parDeFns :: (a -> b) -> (a -> c) -> a -> (b, c)
parDeFns f g a = (f a, g a)
--ORDEN SUPERIOR + LISTAS --
--Ejercicio 1: Definir la función esMultiploDeAlguno/2, que recibe un número y una lista y devuelve True si el número es múltiplo de alguno de los números de la lista. 
esMultiploDeAlguno :: Num -> [Num] -> Bool
esMultiploDeAlguno n lista = any (divideA n) lista
--Ejercicio 2: Armar una función promedios/1, que dada una lista de listas me devuelve la lista de los promedios de cada lista-elemento.
promedios :: [[Num]] -> [Num]
promedios = map promedio 
--Ejercicio 3: Armar una función promediosSinAplazos que dada una lista de listas me devuelve la lista de los promedios de cada lista-elemento, excluyendo los que sean menores a 4 que no se cuentan.
promediosSinAplazos :: [[Num]] -> [Num]
promediosSinAplazos listaDeListas = filter (>= 4) (promedios $ listaDeListas)
--Ejercicio 4: Definir la función mejoresNotas, que dada la información de un curso devuelve la lista con la mejor nota de cada alumno.
mejoresNotas :: [[Num]] -> [Num]
mejoresNotas = map maximum
--Ejercicio 5: Definir la función aprobó/1, que dada la lista de las notas de un alumno devuelve True si el alumno aprobó. Se dice que un alumno aprobó si todas sus notas son 6 o más.
aprobo :: [Num] -> Bool
aprobo = all (>= 6)
--Ejercicio 6: Definir la función aprobaron/1, que dada la información de un curso devuelve la información de los alumnos que aprobaron.
aprobaron :: [[Num]] -> [[Num]]
aprobaron = filter aprobo
--Ejercicio 7: Definir la función divisores/1, que recibe un número y devuelve la lista de divisores. 
divisores :: Num -> [Num]
divisores n = filter (divideA n) [1..n]
--Ejercicio 8: Definir la función exists/2, que dadas una función booleana y una lista devuelve True si la función da True para algún elemento de la lista.
exists :: (a -> Bool) -> [a] -> Bool
exists = any
--Ejercicio 9: Definir la función hayAlgunNegativo/2, que dada una lista de números y un (…algo…) devuelve True si hay algún nro. negativo.
hayAlgunNegativo :: [Num] -> a -> Bool
hayAlgunNegativo lista _ = any (< 0) lista
--Ejercicio 10: Definir la función aplicarFunciones/2, que dadas una lista de funciones y un valor cualquiera, devuelve la lista del resultado de aplicar las funciones al valor.
aplicarFunciones :: [a -> b] -> a -> [b]
aplicarFunciones listaDeFunciones algo = map (\funcion -> funcion algo) listaDeFunciones
--Ejercicio 11: Definir la función sumaF/2, que dadas una lista de funciones y un número, devuelve la suma del resultado de aplicar las funciones al número.
sumaF :: [Num -> Num] -> Num -> Num
sumaF listaDeFunciones n = sum (aplicarFunciones listaDeFunciones n)
--Ejercicio 12: Escribir una función subirHabilidad/2 que reciba un número (que se supone positivo sin validar) y una lista de números, y le suba la habilidad a cada jugador cuidando que ninguno se pase de 12.
subirHabilidad :: Num -> [Num] -> [Num]
subirHabilidad n = cambiarHabilidad (+n)
--Ejercicio 13:  Armar: una función flimitada que recibe una función f y un número n, y devuelve f n garantizando que quede entre 0 y 12 (si f n < 0 debe devolver 0, si f n > 12 debe devolver 12)
flimitada :: (Num -> Num) -> Num -> Num
flimitada f n = (max 0) . (min 12) . f $ n
--Ejercicio 14: Definir una función cambiarHabilidad/2, que reciba una función f y una lista de habilidades, y devuelva el resultado de aplicar f con las garantías de rango que da flimitada.
cambiarHabilidad :: (Num -> Num) -> [Num] -> [Num]
cambiarHabilidad f = map (flimitada f)
--Ejercicio 15: Usar takeWhile/2 para definir las siguientes funciones:
--a) primerosPares/1, que recibe una lista de números y devuelve la sublista hasta el primer no par exclusive.
primerosPares :: [Num] -> [Num]
primerosPares = takeWhile even
--b)primerosDivisores/2, que recibe una lista de números y un número n, y devuelve la sublista hasta el primer número que no es divisor de n exclusive.
primerosDivisores :: Num -> [Num] -> [Num]
primerosDivisores n = takeWhile  (\x -> divideA n x && x /= n)
--c)primerosNoDivisores/2, que recibe una lista de números y un número n, y devuelve la sublista hasta el primer número que sí es divisor de n exclusive.
primerosNoDivisores :: Num -> [Num] -> [Num]
primerosNoDivisores n = takeWhile (not . (divideA n))