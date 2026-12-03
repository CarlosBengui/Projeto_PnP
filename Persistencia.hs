-- | Fase 4: guardar e carregar o modelo treinado.
module Persistencia
  ( guardarModelo
  , carregarModelo
  ) where

import Control.Exception (IOException, evaluate, try)
import qualified Data.Map as Map
import Modelo
import Text.Read (readMaybe)

-- | Escreve o modelo num ficheiro (formato 'show').
guardarModelo :: FilePath -> Modelo -> IO ()
guardarModelo caminho m = writeFile caminho (show m)

-- | Lê o modelo de um ficheiro. Devolve 'Left' com uma mensagem se o
-- ficheiro não existir ou estiver corrompido.
carregarModelo :: FilePath -> IO (Either String Modelo)
carregarModelo caminho = do
  r <- try (readFile caminho >>= \t -> evaluate (length t) >> return t)
         :: IO (Either IOException String)
  return $ case r of
    Left _    -> Left ("Não foi possível ler o ficheiro '" ++ caminho ++ "'.")
    Right txt -> interpretar txt

-- | Converte o texto num modelo e valida-o (notação do no monad Either).
interpretar :: String -> Either String Modelo
interpretar txt = do
  m <- maybe (Left "Ficheiro corrompido: o modelo não pôde ser interpretado.") Right (readMaybe txt)
  validar m

-- | Rejeita modelos vazios ou com ordem inválida.
validar :: Modelo -> Either String Modelo
validar m
  | ordem m < 1              = Left "Modelo inválido: ordem menor que 1."
  | Map.null (contagens m)   = Left "Modelo inválido: sem contagens."
  | otherwise                = Right m
