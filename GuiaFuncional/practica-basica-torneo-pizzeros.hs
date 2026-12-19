-- Punto 1
data Pizzero = Pizzero {
    nombre :: String,
    experiencia :: Int,
    energia :: Int,
    ingredientes :: [String],
    cantPremiosGanados :: Int
} deriving (Show, Eq)

type Horno = (String, Int)

hornoBarro :: Horno
hornoBarro = ("barro", 400)

lucia :: Pizzero
lucia = Pizzero {nombre = "Lucia", experiencia = 12, energia = 80, ingredientes = ["Muzzarella", "Tomate", "Albahaca", "Ajo"], cantPremiosGanados = 3}

tito :: Pizzero
tito = Pizzero {nombre = "Tito", experiencia = 2, energia = 40, ingredientes = ["Muzzarella"], cantPremiosGanados = 0}

-- Punto 2
categoria :: Pizzero -> String
categoria pizzero
    | experiencia pizzero < 3 = "aprendiz"
    | experiencia pizzero < 10 = "pizzero"
    | otherwise = "maestro"

-- Punto 3
bonusDeHorno :: Horno -> Int
bonusDeHorno ("barro", _) = 30
bonusDeHorno ("electrico", temperatura)
    | temperatura > 300 = 20
    | otherwise = 5
bonusDeHorno _ = 0

esHornoCaliente :: Horno -> Bool
esHornoCaliente (_, temperatura) = temperatura > 250

puntaje :: Horno -> Pizzero -> Int
puntaje horno pizzero = 10 * cantPremiosGanados pizzero + bonusDeHorno horno

-- Punto 4
descansar :: Int -> Pizzero -> Pizzero
descansar horas pizzero =
    pizzero {energia = min 100 (energia pizzero + 10 * horas)}

aprenderIngrediente :: String -> Pizzero -> Pizzero
aprenderIngrediente ingrediente pizzero =
    pizzero {ingredientes = ingredientes pizzero ++ [ingrediente]}

hornear :: Horno -> Pizzero -> Pizzero
hornear horno pizzero
    | esHornoCaliente horno && length (ingredientes pizzero) > 3 =
        pizzero {
            energia = max 0 (energia pizzero - 20),
            cantPremiosGanados = cantPremiosGanados pizzero + 1
        }
        
    | otherwise = pizzero{energia = max 0 (energia pizzero - 20)}


-- Punto 5
jornada :: String -> Horno -> Pizzero -> Pizzero
jornada ingrediente horno pizzero = descansar 3.aprenderIngrediente ingrediente.hornear horno $ pizzero

-- El tipo de descansar 3 es Pizzero -> Pizzero
-- El tipo de honear ("barro", 400) es Pizzero -> Pizzero

esMaestro :: Pizzero -> Bool
esMaestro = (== "pizzero").categoria

-- Punto 6
maestros :: [Pizzero] -> [Pizzero]
maestros = filter (\p -> categoria p == "maestro")

nombresDeCansados :: [Pizzero] -> [Pizzero]
nombresDeCansados = filter (\p -> energia p < 30)

alguienSabeUsar :: String -> [Pizzero] -> Bool
alguienSabeUsar ingrediente = any (\p -> sabeUsar ingrediente p)

sabeUsar :: String -> Pizzero -> Bool
sabeUsar ingrediente pizzero = elem ingrediente (ingredientes pizzero)

todosListos :: [Pizzero] -> Bool
todosListos = all (\p -> energia p >= 50)

cantPremiosTotales :: [Pizzero] -> Int
cantPremiosTotales pizzeros = sum (map cantPremiosGanados pizzeros)

conMasIngredientesQue :: Int -> [Pizzero] -> [Pizzero]
conMasIngredientesQue numero = filter (\p -> length (ingredientes p) > numero)

-- Punto 7
cantidadDeIngredientesLargos :: [String] -> Int
cantidadDeIngredientesLargos [] = 0
cantidadDeIngredientesLargos (ingrediente : resto)
    | length ingrediente > 6 = 1 + cantidadDeIngredientesLargos resto
    | otherwise = cantidadDeIngredientesLargos resto

mejorPizzero :: Horno -> [Pizzero] -> Pizzero
mejorPizzero _ [pizzero] = pizzero
mejorPizzero horno (pizzero : resto)
    | puntaje horno pizzero >= puntaje horno (mejorDelResto horno pizzero resto) = pizzero
    | otherwise = mejorDelResto horno pizzero resto

mejorDelResto :: Horno -> Pizzero -> [Pizzero] -> Pizzero
mejorDelResto horno pizzero resto = lucia

-- Punto 8
type Actividad = Pizzero -> Pizzero
hacerRutina :: [Actividad] -> Pizzero -> Pizzero
hacerRutina actividades pizzero = foldl (\estado actividad -> actividad estado) pizzero actividades

rutinaDeSabado :: [Actividad]
rutinaDeSabado = [descansar 2, aprenderIngrediente "rucula", hornear hornoBarro]

-- Punto 10
misterio :: (Ord a) => a -> (c -> a) -> [c] -> [c]
misterio x f ys = filter ((> x) . f) ys

otroMisterio :: Ord b => (a -> b) -> b -> [a] -> Bool
otroMisterio g n = any (> n) . map g