module Main where

import LI12425 (Mapa, Terreno(..), Creditos, Base(..), Portal(..), posicaoPortal, ondasPortal, 
                Onda(..), inimigosOnda, cicloOnda, tempoOnda, entradaOnda, Inimigo(..), 
                Direcao(..), Jogo(..))

import Desenhar
import Eventos
import Graphics.Gloss
import ImmutableTowers
import Tempo ( reageTempo )

janela :: Display
janela = InWindow "Immutable Towers" (1920, 1080) (0, 0)

fundo :: Color
fundo = white

fr :: Int
fr = 60

main :: IO ()
main = do
    putStrLn "Hello from Immutable Towers!"
    imagens <- loadImagens
    let (x, y) = posicaoBase (baseJogo jogoInicial) -- Extrai as coordenadas da base
    let it = ImmutableTowers { estadoJogo = Menu
                             , mapa = exemploMapa
                             , imagensCarregadas = imagens
                             , creditos = creditosBase (baseJogo jogoInicial)
                             , loja = lojaInicial
                             , basePosition = (round x, round y) -- Conversão para (Int, Int)
                             , torres = torresJogo jogoInicial
                             , torreEmPosicionamento = Nothing 
                             , portais = map posicaoPortal (portaisJogo jogoInicial)
                             , jogoAtual = jogoInicial
                             }
    play janela fundo fr it (desenha imagens) reageEventos reageTempo
