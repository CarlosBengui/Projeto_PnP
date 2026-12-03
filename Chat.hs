-- | Fase 4: comandos, estatísticas e ciclo interactivo do chat.
module Chat
  ( Comando (..)
  , Estatisticas (..)
  , lerComando
  , estatisticas
  , chat
  ) where

import Control.Monad (guard)
import qualified Data.Map as Map
import qualified Data.Set as Set
import Geracao
import Modelo
import System.IO (hFlush, isEOF, stdout)
import Text.Read (readMaybe)
import Tokenizador (tokenizar)

-- | Comandos reconhecidos pelo chat.
data Comando = Temperatura Double | Info | Sair | Texto String
  deriving (Show, Eq)

-- | Dados mostrados pelo comando /info.
data Estatisticas = Estatisticas
  { nOrdem    :: Int
  , nVocab    :: Int
  , nContextos :: Int
  }

instance Show Estatisticas where
  show (Estatisticas o v c) =
    "Modelo de " ++ nomeOrdem o
      ++ " | vocabulário: " ++ show v ++ " palavras"
      ++ " | contextos: " ++ show c

-- | Nome legível da ordem do modelo.
nomeOrdem :: Int -> String
nomeOrdem 1 = "unigramas"
nomeOrdem 2 = "bigramas"
nomeOrdem 3 = "trigramas"
nomeOrdem n = show n ++ "-gramas"

-- | Estatísticas de um modelo.
estatisticas :: Modelo -> Estatisticas
estatisticas m = Estatisticas
  { nOrdem     = ordem m
  , nVocab     = Set.size (vocab m)
  , nContextos = Map.size (contagens m)
  }

-- | Interpreta uma linha. 'Nothing' indica um comando mal formado.
lerComando :: String -> Maybe Comando
lerComando linha = case words linha of
  ["/temperatura", v] -> do
    t <- readMaybe v
    guard (t > 0)
    return (Temperatura t)
  ("/temperatura" : _) -> Nothing
  ["/info"]            -> Just Info
  ["/sair"]            -> Just Sair
  _                    -> Just (Texto linha)

-- | Arranca o chat com temperatura 1.0 e uma semente fixa (reprodutível).
chat :: Modelo -> IO ()
chat m = do
  putStrLn "Mini-Chat-H. Escreva /sair para terminar."
  ciclo m 1.0 (Semente 42)

-- | Ciclo recursivo: lê uma linha, executa o comando e repete.
ciclo :: Modelo -> Double -> Semente -> IO ()
ciclo m temp sem = do
  putStr "Utilizador> "
  hFlush stdout
  fim <- isEOF
  if fim
    then putStrLn ""
    else do
      linha <- getLine
      case lerComando linha of
        Nothing -> do
          putStrLn "Comando inválido."
          ciclo m temp sem
        Just Sair -> putStrLn "Até à próxima!"
        Just Info -> do
          print (estatisticas m)
          ciclo m temp sem
        Just (Temperatura t) -> do
          putStrLn ("Temperatura ajustada para " ++ show t)
          ciclo m t sem
        Just (Texto s)
          | null (words s) -> ciclo m temp sem
          | otherwise -> do
              let entrada     = tokenizar s
                  gerados     = gerar m temp 30 entrada (aleatorios sem)
                  novaSemente = iterate proximo sem !! (length gerados + 1)
              putStrLn ("Modelo> " ++ unwords (entrada ++ gerados))
              ciclo m temp novaSemente
