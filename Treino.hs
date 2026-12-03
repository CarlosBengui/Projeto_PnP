-- | Fase 2: treino do modelo e avaliação por perplexidade.
module Treino
  ( treinar
  , perplexidade
  ) where

import qualified Data.List as L
import qualified Data.Map.Strict as Map
import Modelo
import Tokenizador (Token, ngramas, vocabulario)

-- | Treina um modelo de ordem @n@ acumulando as contagens dos n-gramas.
treinar :: Int -> [Token] -> Modelo
treinar n ts = Modelo
  { ordem     = n
  , vocab     = vocabulario ts
  , contagens = L.foldl' acumula Map.empty (ngramas n ts)
  }
  where
    acumula :: Map.Map [Token] (Map.Map Token Int)
            -> ([Token], Token)
            -> Map.Map [Token] (Map.Map Token Int)
    acumula acc (ctx, w) =
      Map.insertWith (Map.unionWith (+)) ctx (Map.singleton w 1) acc

-- | PP = exp( -(1/N) * soma de log P(w | contexto) ). Quanto menor, melhor.
perplexidade :: Modelo -> [Token] -> Double
perplexidade m ts
  | n == 0    = 1 / 0   -- sem dados de teste, não há como avaliar
  | otherwise = exp . negate . (/ fromIntegral n) . L.foldl' (+) 0 . map logProb $ pares
  where
    pares = ngramas (ordem m) ts
    n     = length pares
    logProb (ctx, w) = log (probabilidade m ctx w)
