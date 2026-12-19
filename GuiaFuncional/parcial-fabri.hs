-- Punto 1
-- f1 :: (d -> e) -> (b -> (d,e)) -> [(a,b)] -> [e]
-- f1 x y z = map(x . fst) (map (y . snd) z)

-- Punto 2
f2 :: Number a => (a -> Bool) -> (b -> a) -> (a -> b) -> [a] -> Bool
f2 condicion modificador1 modificador2 lista = sum(map modificador1 (map modificador2 (filter condicion lista))) > 100

f2 condicion modificador1 modificador2 lista = (> 100) . sum . map modificador1 . map modificador2 .filter condicion $ lista

-- Punto 3
aparear :: [a] -> [a] -> [c]
aparear [] [] = []
aparear [] (cabeza : resto) = (cabeza : resto)
aparear (cabeza : resto) [] = (cabeza : resto)
aparear (cabeza1 : resto1) (cabeza2 : resto2) = [cabeza1, cabeza2] ++ aparear resto1 resto2

-- Punto 4
data Libro  = Libro {
    titulo :: String,
    autor :: String,
    estaDisponible :: Bool
}

marcarComoPrestado :: Libro -> Libro
marcarComoPrestado libro = libro {estaDisponible = False}

sacarPrimerasLetras :: Int -> Libro -> Libro
sacarPrimerasLetras n libro = libro { titulo = sacarLetras n (titulo libro) }

sacarLetras :: Int -> String -> String
sacarLetras n titulo
    | n < length titulo = drop n titulo
    | otherwise = "PdeP"

cambiarAutor :: String -> Libro -> Libro
cambiarAutor nuevoAutor libro = libro { autor = nuevoAutor }

-- Punto 5
procesarLibro :: [Libro -> Libro] -> Libro -> Libro
procesarLibro transformaciones libro = foldl(\acc trans -> trans acc) libro transformaciones
