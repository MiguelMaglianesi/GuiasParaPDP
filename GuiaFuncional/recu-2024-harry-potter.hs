-- Punto 1
data Mago = Mago {
    nombre :: String,
    edad :: Int,
    salud :: Int,
    hechizos :: [Hechizo]
}

type Hechizo = Mago -> Mago

curar :: Int -> Hechizo
curar cantidadCurada mago = mago {salud = salud mago + cantidadCurada}

lanzarRayo :: Hechizo
lanzarRayo mago
    | salud mago > 10 = mago {salud = salud mago - 10}
    | otherwise = mago {salud = salud mago `div` 2}

amnesia :: Int -> Hechizo
amnesia cantHechizosOlviddos mago = olvidarHechizo cantHechizosOlviddos mago

olvidarHechizo :: Int -> Mago -> Mago
olvidarHechizo cantidad mago = mago {hechizos = drop cantidad (hechizos mago)}

confundir :: Hechizo
confundir mago
    | null (hechizos mago) = mago
    | otherwise = head (hechizos mago) mago

-- Punto 2
poder :: Mago -> Int
poder mago = (+ salud mago) . (* edad mago) $ cantHechizos mago

cantHechizos :: Mago -> Int
cantHechizos mago = length (hechizos mago)

danio :: Mago -> Hechizo -> Int
danio mago hechizo = salud mago - salud (hechizo mago)

diferenciaDePoder :: Mago -> Mago -> Int
diferenciaDePoder mago otroMago = abs (poder mago - poder otroMago)

-- Punto 3
data Academia = Academia {
    magos :: [Mago],
    examenDeIngreso :: Mago -> Bool
}

rincenWindSinHechizos :: Academia -> Bool
rincenWindSinHechizos = any(\mago -> null (hechizos mago)) . filter(esRincewind) . magos

esRincewind :: Mago -> Bool
esRincewind mago = nombre mago == "Rincenwind"

todosMagosViejosSonNionios :: Academia -> Bool
todosMagosViejosSonNionios = all(esNionio) . filter(esViejo) . magos

esNionio :: Mago -> Bool
esNionio mago = (> salud mago) . length . hechizos $ mago

esViejo :: Mago -> Bool
esViejo mago = edad mago > 50

cantidadMagosRechazados :: Academia -> Int
cantidadMagosRechazados academia = length . filter(not . examenDeIngreso academia) $ magos academia

edadTotalMagos :: Academia -> Int
edadTotalMagos academia = sum . map(edad) . filter(sabeMasDe 10) . magos $ academia

sabeMasDe :: Int -> Mago -> Bool
sabeMasDe cantidad mago = length (hechizos mago) > cantidad

-- Punto 4
maximoSegun criterio valor comparables = foldl1 (mayorSegun $ criterio valor) comparables

mayorSegun evaluador comparable1 comparable2
    | evaluador comparable1 >= evaluador comparable2 = comparable1
    | otherwise = comparable2

mejorHechizoContra :: Mago -> Mago -> Hechizo
mejorHechizoContra mago objetivo = maximoSegun danio mago (hechizos objetivo)

mejorOponente :: Mago -> Academia -> Mago
mejorOponente mago academia = maximoSegun diferenciaDePoder mago (magos academia)

-- Punto 5
noPuedeGanarle :: Mago -> Mago -> Bool
noPuedeGanarle mago otroMago = (== salud mago) . salud . foldl(\acc hechizo -> hechizo acc) mago $ (hechizos otroMago)