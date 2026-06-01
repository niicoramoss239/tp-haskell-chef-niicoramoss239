module Library where
import PdePreludat

data Participante = Participante {
    nombre :: String,
    trucos :: [Truco],
    especialidad :: Plato
} deriving (Show)

data Plato = Plato {
    dificultad :: Number,
    componentes :: [Componente]
} deriving (Show, Eq)

data Componente = Componente {
    ingrediente :: String,
    cantidad :: Number
} deriving (Show, Eq)

fideos :: Plato
fideos = Plato {
    dificultad = 6,
    componentes = [Componente {ingrediente = "sal", cantidad = 2},
                    Componente {ingrediente = "Azucar", cantidad = 4}]
}



modificarComponentes :: ([Componente] -> [Componente]) -> Plato -> Plato
modificarComponentes unaFuncion unPlato = unPlato { componentes = unaFuncion . componentes $ unPlato
}
agregarIngrediente :: String -> Number -> [Componente] -> [Componente]
-- Caso base (lista vacia) --
agregarIngrediente nombreIngrediente cantIngrediente [] = [Componente nombreIngrediente cantIngrediente]
-- Caso recursivo (recorro lista y busco nombreIngrediente)
agregarIngrediente nombreIngrediente cantIngrediente (x:xs)
    | ingrediente x == nombreIngrediente = x {cantidad = cantidad x + cantIngrediente} : xs
    | otherwise = x : agregarIngrediente nombreIngrediente cantIngrediente xs

duplicarUnComponente :: Componente -> Componente
duplicarUnComponente unComponente = unComponente {
    cantidad = cantidad unComponente * 2
}

tiene10GramosoMas :: Componente -> Bool
tiene10GramosoMas unComponente = cantidad unComponente >= 10

tiene :: String -> Plato -> Bool
tiene nombreIngrediente unPlato = elem nombreIngrediente (map ingrediente (componentes unPlato))

salMayora2 :: Componente -> Bool
salMayora2 unComponente = (ingrediente unComponente == "sal") && (cantidad unComponente > 2)


-- PARTE A --
type Truco = Plato -> Plato
-- 1.
endulzar :: Number -> Truco
endulzar cantazucar = modificarComponentes . (agregarIngrediente "azucar") $ cantazucar
-- 2.
salar :: Number -> Truco
salar cantsal = modificarComponentes . (agregarIngrediente "sal") $ cantsal
-- 3.
darSabor :: Number -> Number -> Truco 
darSabor cantsal cantazucar = (endulzar cantazucar) . (salar cantsal)
-- 4.
duplicarPorcion :: Truco
duplicarPorcion  = modificarComponentes . map $ duplicarUnComponente
-- 5.
simplificar :: Truco
simplificar unPlato
    | esComplejo unPlato = modificarComponentes (filter tiene10GramosoMas) (unPlato {dificultad = 5})
    | otherwise = unPlato


-- 1.
esVegano :: Plato -> Bool
esVegano unPlato = not ((tiene "carne" unPlato) || (tiene "huevo" unPlato) || (tiene "leche" unPlato) || (tiene "queso" unPlato) || (tiene "yogurt" unPlato))
-- 2.
esSinTacc :: Plato -> Bool 
esSinTacc unPlato = not (tiene "harina" unPlato)
-- 3.
esComplejo :: Plato -> Bool
esComplejo unPlato = 
    (dificultad unPlato > 7) && ((length . componentes) unPlato > 5)
-- 4.
noAptoHipertension :: Plato -> Bool
noAptoHipertension unPlato = any salMayora2 (componentes unPlato)

-- PARTE B --

-- data Participante = Participante {
--     nombre :: String,
--     trucos :: [Truco],
--     especialidad :: Plato
-- } deriving (Show, Eq)

-- data Plato = Plato {
--     dificultad :: Number,
--     componentes :: [Componente]
-- } deriving (Show, Eq)

-- data Componente = Componente {
--     ingrediente :: String,
--     cantidad :: Number
-- } deriving (Show, Eq)

platoPepe :: Plato
platoPepe = Plato {
    dificultad = 7,
    componentes = []
}

pepe :: Participante
pepe = Participante {
    nombre = "Pepe Ronccino",
    trucos = [darSabor 2 5, simplificar, duplicarPorcion],
    especialidad = platoPepe
}

-- PARTE C --
-- recordemos tpye Truco = Plato -> Plato
aplicarTruco :: Truco -> Plato -> Plato
aplicarTruco unTruco unPlato = unTruco unPlato

sumadepesos :: Plato -> Number
sumadepesos unPlato = sum . map cantidad . componentes $ unPlato

-- true si plato 1 mejor que plato2
comparacionPlatos :: Plato -> Plato -> Bool
comparacionPlatos plato1 plato2 = (dificultad plato1 > dificultad plato2) && (sumadepesos plato1 < sumadepesos plato2)

cocinar :: Participante -> Plato
cocinar unParticipante = foldr aplicarTruco (especialidad unParticipante) (trucos unParticipante)

esMejorQue :: Plato -> Plato -> Plato
esMejorQue plato1 plato2
    | comparacionPlatos plato1 plato2 = plato1
    | otherwise = plato2

-- Plantie esta funcion para poder saber que participante es el estrella luego de cocinar y comparar se plato con el resto
esMejorQueConParticipantesQueCocinaron :: Participante -> Participante -> Participante
esMejorQueConParticipantesQueCocinaron p1 p2
    | comparacionPlatos (cocinar p1) (cocinar p2) = p1
    | otherwise = p2

participanteEstrella :: [Participante] -> Participante
participanteEstrella listaParticipantes = foldl1 esMejorQueConParticipantesQueCocinaron listaParticipantes

-- PARTE D --

componentesInfinitos :: Number -> [Componente]
componentesInfinitos n = Componente ("ingrediente " ++ show n) n : componentesInfinitos (n+1)

platinum :: Plato
platinum = Plato {
    dificultad = 10,
    componentes = componentesInfinitos 1
}

-- ¿Qué sicede si aplicamos cada uno de los trucos modelados en la Parte A al platinum?
-- Rta: En endulzar, salar, darSabor cuando entra a la funcion "agregar ingrediente" podría romper (va a romper), ya que si encuentra el ingrediente en algun componente podría salir de la recorrida por la lista, pero como el azucar y la sal no estan en platinum, la recorreria infinitamente.
--      En Simplificar y DuplicarPorcion, en mi caso me rompio y se me trabo la compu, pero se podría usar con "take" para hacerlo solo en ciertos elementos.

-- ¿Cuales de las preguntas de la Parte A, se pueden responder sobre platinum?
-- Rta: en esVegano y esSinTacc tambien recorre la lista y se cuelga si no encuentra el ingrediente, con Es complejo lo mismo por el length y noAptoHipertension tmabien por el any.

-- ¿Se puede saber si el platinum es mejor que otro plato?
-- Rta: si lo razonamos podríamos decir que aunque tiene dificultad 10, la suma de pesos va a tender a infinito, pero si lo intentamos probar por consola tambien rompe.