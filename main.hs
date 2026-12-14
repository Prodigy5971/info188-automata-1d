module Main where

import Automata
  ( Automata(..)
  , inicializarAleatorio
  , inicializarCentrado
  , renderFila
  , simular
  )
import Control.Monad (forM_)
import Control.Monad.State (evalState)
import System.Environment (getArgs)
import System.Exit (die)
import System.Random (newStdGen)
import Text.Read (readMaybe)

main :: IO ()
main = do
  args <- getArgs
  (r, ancho, gens, aleatorio) <- parsearArgs args

  autInicial <-
    if aleatorio
      then do
        g <- newStdGen
        let (autRand, _) = inicializarAleatorio ancho r g
        return autRand
      else return (inicializarCentrado ancho r)

  let historia :: [Automata]
      historia = evalState (simular gens) autInicial

  forM_ (take gens historia) $ \estado ->
    putStrLn (renderFila (celdas estado))

parsearArgs :: [String] -> IO (Int, Int, Int, Bool)
parsearArgs [sRegla, sAncho, sGens] =
  validarValores sRegla sAncho sGens False
parsearArgs [sRegla, sAncho, sGens, flag]
  | flag == "--random" || flag == "-r" =
      validarValores sRegla sAncho sGens True
  | otherwise = usoError
parsearArgs _ = usoError

validarValores :: String -> String -> String -> Bool -> IO (Int, Int, Int, Bool)
validarValores sRegla sAncho sGens aleatorio = do
  r     <- leerEntero "regla" sRegla
  ancho <- leerEntero "ancho" sAncho
  gens  <- leerEntero "generaciones" sGens
  if r < 0 || r > 255
    then die "Error: <regla> debe estar entre 0 y 255."
    else if ancho <= 0
      then die "Error: <ancho> debe ser mayor que 0."
      else if gens < 0
        then die "Error: <generaciones> debe ser mayor o igual a 0."
        else return (r, ancho, gens, aleatorio)

leerEntero :: String -> String -> IO Int
leerEntero nombre txt = case readMaybe txt of
  Just v  -> return v
  Nothing -> die ("Error: argumento '" ++ nombre ++ "' invalido: " ++ txt)

usoError :: IO a
usoError = die "Uso: ./prog <regla> <ancho> <generaciones> [--random | -r]"