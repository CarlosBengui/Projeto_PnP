-- | Fase 2: tipo do modelo, probabilidades e distribuição.
module Modelo
  ( Modelo (..)
  , probabilidade
  , distribuicao
  , distribuicaoGlobal
  , ultimos
  ) where

import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Tokenizador (Token)

-- | Modelo de n-gramas: cada contexto associado às contagens das palavras
-- que o seguem no texto de treino.
data Modelo = Modelo
  { ordem     :: Int                          -- ^ n do n-grama
  , vocab     :: Set Token
  , contagens :: Map [Token] (Map Token Int)  -- ^ contexto -> palavra -> contagem
  } deriving (Show, Read)

-- | Os últimos @k@ elementos de uma lista.
ultimos :: Int -> [a] -> [a]
ultimos k xs = drop (length xs - k) xs

-- | P(w | c) com suavização de Laplace:
-- (contagem(c, w) + 1) / (contagem(c) + V).
probabilidade :: Modelo -> [Token] -> Token -> Double
probabilidade m ctx w =
  let c         = ultimos (ordem m - 1) ctx
      seguintes = Map.findWithDefault Map.empty c (contagens m)
      cw        = Map.findWithDefault 0 w seguintes
      total     = sum (Map.elems seguintes)
      v         = Set.size (vocab m)
  in fromIntegral (cw + 1) / fromIntegral (total + v)

-- | Probabilidades (frequências relativas) das palavras vistas depois de
-- um contexto. Devolve um Map vazio se o contexto nunca foi visto.
distribuicao :: Modelo -> [Token] -> Map Token Double
distribuicao m ctx = (\c -> fromIntegral c / total) <$> seguintes
  where
    seguintes = Map.findWithDefault Map.empty (ultimos (ordem m - 1) ctx) (contagens m)
    total     = fromIntegral (sum (Map.elems seguintes)) :: Double

-- | Frequências relativas de todas as palavras, sem olhar ao contexto.
-- Serve de recurso quando o contexto nunca foi visto no treino.
distribuicaoGlobal :: Modelo -> Map Token Double
distribuicaoGlobal m = (\c -> fromIntegral c / total) <$> globais
  where
    globais = Map.unionsWith (+) (Map.elems (contagens m))
    total   = fromIntegral (sum (Map.elems globais)) :: Double
