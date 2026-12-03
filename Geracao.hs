-- | Fase 3: gerador pseudoaleatório puro, amostragem e geração de texto.
module Geracao
  ( Semente (..)
  , proximo
  , aleatorios
  , amostrar
  , gerar
  ) where

import Data.Map (Map)
import qualified Data.Map as Map
import Modelo
import Tokenizador (Token)

-- | Estado do gerador pseudoaleatório (congruencial linear).
newtype Semente = Semente Int deriving (Show, Eq)

-- | Passo seguinte do gerador.
proximo :: Semente -> Semente
proximo (Semente s) = Semente ((1103515245 * s + 12345) `mod` 2147483648)

-- | Lista infinita de números em [0, 1[. Só é calculado o que se consome.
aleatorios :: Semente -> [Double]
aleatorios = map paraDouble . drop 1 . iterate proximo
  where
    paraDouble :: Semente -> Double
    paraDouble (Semente s) = fromIntegral s / 2147483648

-- | Escolhe uma palavra: aplica a temperatura (p^(1/T)), normaliza e
-- percorre as probabilidades acumuladas até ultrapassar @u@.
amostrar :: Double -> Map Token Double -> Double -> Token
amostrar t dist u
  | Map.null dist = "."
  | otherwise =
      case [w | (w, a) <- zip palavras acumuladas, a > u] of
        (w : _) -> w
        []      -> last palavras
  where
    expoente    = 1 / max 0.05 t          -- evita T = 0 ou negativo
    ajustada    = fmap (** expoente) dist
    total       = sum (Map.elems ajustada)
    normalizada = fmap (/ total) ajustada
    palavras    = Map.keys normalizada
    acumuladas  = scanl1 (+) (Map.elems normalizada)

-- | Gera até @k@ palavras a partir de um contexto, consumindo um número
-- aleatório por palavra. Pára ao produzir um ponto final.
gerar :: Modelo -> Double -> Int -> [Token] -> [Double] -> [Token]
gerar _ _ _ _ [] = []
gerar m t k ctx (u : us)
  | k <= 0    = []
  | w == "."  = [w]
  | otherwise = w : gerar m t (k - 1) ctx' us
  where
    d    = distribuicao m ctx
    dist = if Map.null d then distribuicaoGlobal m else d
    w    = amostrar t dist u
    ctx' = ultimos (ordem m - 1) (ctx ++ [w])
