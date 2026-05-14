module Library where
import PdePreludat

data Paquete = UnPaquete {
    destinatario :: String,
    peso :: Number,
    urgente :: Bool,
    delicadeza :: Number
} deriving Show

ket :: Paquete
ket = UnPaquete{
    destinatario = "Ket",
    peso = 1,
    delicadeza = 3,
    urgente = True
}

-- Multiples constructores
data Clima = Soleado | Lluvioso | Nevado deriving (Show, Eq)

type Vuelo = [Paquete]

-- esProtegible :: Number -> (Paquete -> Bool)
esProtegible :: Number -> Paquete -> Bool
esProtegible x paquete = (delicadeza paquete) < x

cualesPuedeLlevar :: Vuelo -> Number -> [Paquete]
cualesPuedeLlevar vuelo nivel = filter (esProtegible nivel) vuelo

factorClimatico :: Clima -> Number
factorClimatico Soleado = 0
factorClimatico Lluvioso = 30
factorClimatico Nevado = 50

recargo :: Clima -> Number -> Paquete  -> Number
recargo clima nivelMagia paquete = (peso paquete) * nivelMagia + (factorClimatico clima) 

esAfortunado :: Vuelo -> Bool
esAfortunado vuelo = all traeSuerte vuelo

traeSuerte :: Paquete -> Bool
traeSuerte  = even.length.destinatario

sonAccesibles :: Vuelo -> Vuelo
sonAccesibles vuelo = filter (esAccesible) vuelo

esAccesible :: Paquete -> Bool
esAccesible = (<50).(recargo Lluvioso 10)

dificilDeManiobrar :: Vuelo -> [Paquete]
dificilDeManiobrar vuelo = filter(\p -> peso p > delicadeza p / 2) vuelo

type Hechizo = Paquete -> Paquete

-- Hacer hechizo de paciencia

paciencia :: Hechizo
paciencia paquete = paquete {urgente = False}

alivianar :: Hechizo
alivianar paquete = modificarPesoSiPuede (-2) paquete

pesoModificado :: Paquete -> Number -> Number
pesoModificado paquete cantidad = peso paquete + cantidad

modificarPesoSiPuede :: Number -> Paquete -> Paquete
modificarPesoSiPuede cantidad paquete = paquete {peso = max (pesoModificado paquete cantidad) 0}

reforzar :: Number -> Hechizo
reforzar cantidad paquete = paquete {delicadeza = delicadeza paquete - cantidad}

type Catalogo = [Hechizo]

-- hacer catalogo de kiki

potente :: Catalogo 
potente = [alivianar, reforzar 3, reforzar 10]

catalogoDeKiki :: Catalogo
catalogoDeKiki = [alivianar, paciencia]

simularHechizo :: Catalogo -> Paquete -> [Paquete]
simularHechizo catalogo paquete = map ($ paquete) catalogo 
