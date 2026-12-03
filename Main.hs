-- | Programa principal: modos @treinar@ e @chat@.
module Main (main) where

import Chat (chat)
import Control.Monad (forM_)
import qualified Data.List as L
import Data.Ord (comparing)
import qualified Data.Set as Set
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import Modelo (ordem)
import Persistencia (carregarModelo, guardarModelo)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hSetEncoding, stdin, stdout)
import Text.Printf (printf)
import Tokenizador (dividir, tokenizar, vocabulario)
import Treino (perplexidade, treinar)

main :: IO ()
main = do
  setLocaleEncoding utf8
  hSetEncoding stdin utf8
  hSetEncoding stdout utf8
  args <- getArgs
  case args of
    ["treinar", corpus]        -> modoTreinar corpus "modelo.txt"
    ["treinar", corpus, saida] -> modoTreinar corpus saida
    ["chat", ficheiro]         -> modoChat ficheiro
    _ -> putStrLn uso >> exitFailure

-- | Mensagem de ajuda.
uso :: String
uso = unlines
  [ "Uso:"
  , "  runghc Main.hs treinar corpus.txt [modelo.txt]"
  , "  runghc Main.hs chat modelo.txt"
  ]

-- | Lê o corpus, treina n = 2 e n = 3, mostra as perplexidades e guarda o melhor.
modoTreinar :: FilePath -> FilePath -> IO ()
modoTreinar corpus saida = do
  texto <- readFile corpus
  let tokens             = tokenizar texto
      (treino, teste)    = dividir 0.9 tokens
      resultados         = [(m, perplexidade m teste) | n <- [2, 3], let m = treinar n treino]
      (melhor, _)        = L.minimumBy (comparing snd) resultados
  printf "Tokens: %d | Vocabulário: %d\n" (length tokens) (Set.size (vocabulario tokens))
  forM_ resultados $ \(m, pp) ->
    printf "n = %d -> perplexidade %.1f\n" (ordem m) pp
  guardarModelo saida melhor
  printf "Melhor modelo (n = %d) guardado em %s\n" (ordem melhor) saida

-- | Carrega o modelo e inicia o chat.
modoChat :: FilePath -> IO ()
modoChat ficheiro = do
  r <- carregarModelo ficheiro
  case r of
    Left erro -> putStrLn ("Erro: " ++ erro) >> exitFailure
    Right m   -> chat m
