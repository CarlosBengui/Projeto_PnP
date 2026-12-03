-- | Fase 1: tokenização, vocabulário, divisão treino/teste e n-gramas.
module Tokenizador
  ( Token
  , (|>)
  , tokenizar
  , vocabulario
  , dividir
  , ngramas
  ) where

import Data.Char (isAlphaNum, toLower)
import qualified Data.List as L
import Data.Set (Set)
import qualified Data.Set as Set

-- | Uma palavra (ou sinal de pontuação) do texto.
type Token = String

-- | Operador de encadeamento: @x |> f = f x@.
infixl 1 |>
(|>) :: a -> (a -> b) -> b
x |> f = f x

-- | Converte texto em tokens: minúsculas, pontuação (. , ? !) como tokens
-- próprios, e qualquer outro símbolo tratado como separador.
tokenizar :: String -> [Token]
tokenizar texto =
  texto
    |> map toLower
    |> map (\c -> if isAlphaNum c || c `elem` pontuacao then c else ' ')
    |> concatMap (\c -> if c `elem` pontuacao then [' ', c, ' '] else [c])
    |> words
    |> filter (/= "")
  where
    pontuacao :: String
    pontuacao = ".,?!"

-- | Conjunto das palavras distintas.
vocabulario :: [Token] -> Set Token
vocabulario = Set.fromList

-- | Divide uma lista numa parte inicial (proporção @p@) e no resto.
-- Exemplo: @dividir 0.9 xs@ dá 90 % para treino e 10 % para teste.
dividir :: Double -> [a] -> ([a], [a])
dividir p xs = splitAt (floor (p * fromIntegral (length xs))) xs

-- | Todos os pares (contexto de n-1 palavras, palavra seguinte).
ngramas :: Int -> [Token] -> [([Token], Token)]
ngramas n ts
  | n < 1 = []
  | otherwise =
      [ (init g, last g)
      | g <- map (take n) (L.tails ts)
      , length g == n
      ]
