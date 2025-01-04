module Main where

import LI12425 (Mapa, Terreno(..))
import Desenhar
import Eventos
import Graphics.Gloss
import ImmutableTowers
import Tempo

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
    let it = ImmutableTowers { estadoJogo = Menu, mapa = exemploMapa }
    play janela fundo fr it (desenha imagens) reageEventos reageTempo
