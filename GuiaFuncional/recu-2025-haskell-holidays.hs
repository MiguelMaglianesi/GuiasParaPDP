-- Punto 1
data Persona = Persona {
    nombre :: String,
    nivelStress :: Int,
    preferencias :: [String],
    cantidadAmigues :: Int
}

type Contingente = [Persona]

totalStressGlotonas :: Contingente -> Int
totalStressGlotonas = sum . map nivelStress . filter (elem "gastronomia" . preferencias)

esRaro :: Contingente -> Bool
esRaro = all (even . cantidadAmigues)

data PlanTuristico
    = VillaGesel Int
    | LasToninas Bool
    | PuertoMadryn
    | LaAdela
    deriving (Show, Eq)

hayAlgunPlanPiola :: [PlanTuristico] -> Persona -> Bool
hayAlgunPlanPiola planesTuristicos persona = any (esPiolaPara persona) planesTuristicos

tieneStress :: Persona -> Bool
tieneStress persona = nivelStress persona > 0

esPiolaPara :: Persona -> PlanTuristico -> Bool
esPiolaPara persona (VillaGesel mes)
    | mes == 1 || mes == 2 = False
    | otherwise = tieneStress persona
esPiolaPara persona (LasToninas conPlata)
    | conPlata = tieneStress persona
    | otherwise = False
esPiolaPara _ _ = False

-- True
-- hayAlgunPlanPiola [VillaGesel 2, LasToninas True, LaAdela] Persona {nombre = "Tomas", nivelStress = 50, preferencias = ["mar", "gastronomia"], cantidadAmigues = 4}

-- False
-- hayAlgunPlanPiola [VillaGesel 2, LasToninas False, LaAdela] Persona {nombre = "Tomas", nivelStress = 50, preferencias = ["mar", "gastronomia"], cantidadAmigues = 4}

vacacionar :: [PlanTuristico] -> Persona -> Persona
vacacionar planes persona = foldl(\acc plan -> viajar plan acc) persona planes

viajar :: PlanTuristico -> Persona -> Persona
viajar (VillaGesel mes) persona 
    | mes == 1 || mes == 2 = modificarStress (+10) persona
    | otherwise = modificarStress (`div` 2) persona
viajar (LasToninas conPlata) persona
    | conPlata = modificarStress (`div` 2) persona
    | otherwise = modificarStress (+(10 * cantidadAmigues persona)) persona
viajar PuertoMadryn persona = persona {cantidadAmigues = cantidadAmigues persona + 1}
viajar _ persona = persona

modificarStress :: (Int -> Int) -> Persona -> Persona
modificarStress f persona = persona {nivelStress = f (nivelStress persona)}