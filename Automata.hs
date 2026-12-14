module Automata
  ( Automata(..)
  , inicializarCentrado
  , inicializarAleatorio
  , evaluarVecindad
  , paso
  , simular
  , renderFila
  ) where

import Control.Monad (replicateM)
import Control.Monad.State (State, get, modify, runState)
import System.Random (StdGen, random)

data Automata = Automata
  { celdas     :: [Bool]
  , regla      :: Int
  , generacion :: Int
  } deriving (Show, Eq)

-- Fila inicial con una sola célula viva al medio
inicializarCentrado :: Int -> Int -> Automata
inicializarCentrado ancho r =
  let centro = ancho `div` 2
      fila   = [i == centro | i <- [0 .. ancho - 1]]
  in Automata
       { celdas     = fila
       , regla      = r
       , generacion = 0
       }

-- Fila inicial aleatoria usando StdGen
inicializarAleatorio :: Int -> Int -> StdGen -> (Automata, StdGen)
inicializarAleatorio ancho r gen0 =
  let (fila, gen1) = generarBooleans ancho gen0
      aut = Automata
        { celdas     = fila
        , regla      = r
        , generacion = 0
        }
  in (aut, gen1)

generarBooleans :: Int -> StdGen -> ([Bool], StdGen)
generarBooleans n g = runState (replicateM n extraerBit) g
  where
    extraerBit :: State StdGen Bool
    extraerBit = do
      gen <- get
      let (b, gen') = random gen
      modify (const gen')
      return b

-- Convierte la regla (0..255) y la vecindad (izq, centro, der) al siguiente estado
evaluarVecindad :: Int -> (Bool, Bool, Bool) -> Bool
evaluarVecindad r (izq, cen, der) =
  let idx :: Int
      idx = (bit izq * 4) + (bit cen * 2) + bit der
  in ((r `shiftR` idx) .&. 1) == 1
  where
    bit :: Bool -> Int
    bit True  = 1
    bit False = 0

    shiftR :: Int -> Int -> Int
    shiftR x k = x `div` (2 ^ k)

    (.&.) :: Int -> Int -> Int
    a .&. b = sum [ 2 ^ i
                   | i <- [0 .. 7 :: Int]
                   , ((a `div` (2 ^ i)) `mod` 2) == 1
                   && ((b `div` (2 ^ i)) `mod` 2) == 1
                   ]

-- Vecindades con bordes periódicos (wrap-around)
vecindadesPeriodicas :: [Bool] -> [(Bool, Bool, Bool)]
vecindadesPeriodicas [] = []
vecindadesPeriodicas xs =
  let n   = length xs
      izq i = xs !! ((i - 1 + n) `mod` n)
      cen i = xs !! i
      der i = xs !! ((i + 1) `mod` n)
  in [ (izq i, cen i, der i) | i <- [0 .. n - 1] ]

-- Un paso de simulación sobre el estado actual
paso :: State Automata ()
paso = do
  actual <- get
  let rActual   = regla actual
      genActual = generacion actual
      vecinos   = vecindadesPeriodicas (celdas actual)
      nuevas    = map (evaluarVecindad rActual) vecinos
  modify (\a -> a { celdas = nuevas, generacion = genActual + 1 })

-- Simula n generaciones devolviendo el historial (parte desde el estado actual)
simular :: Int -> State Automata [Automata]
simular n = do
  inicial <- get
  futuros <- replicateM n (paso >> get)
  return (inicial : futuros)

-- Pasa la fila de células a '#' y ' '
renderFila :: [Bool] -> String
renderFila = map (\b -> if b then '#' else ' ')