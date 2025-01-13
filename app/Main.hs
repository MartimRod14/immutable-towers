module Main where

import LI12425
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
    let it = estadoInicial { imagensCarregadas = imagens }
    play janela fundo fr it (desenha imagens) reageEventos reageTempo
