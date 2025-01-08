module Eventos where

import LI12425 (Terreno(..), Torre(..), Projetil(..), TipoProjetil(..),Duracao(..))
import Graphics.Gloss.Interface.Pure.Game
import ImmutableTowers
import Desenhar (tamanhoBloco)
import Tarefa1 (posicaoValida)



reageEventos :: Event -> ImmutableTowers -> ImmutableTowers
-- Inicia o jogo
reageEventos (EventKey (SpecialKey KeyEnter) Down _ _) it =
    it { estadoJogo = JogoAtivo }

-- Encerra o jogo
reageEventos (EventKey (SpecialKey KeyEsc) Down _ _) it =
    it { estadoJogo = Fim False }

-- Compra de Torre Tipo 1 (custo 50 créditos)
reageEventos (EventKey (Char '1') Down _ _) it
    | creditos it >= 50 && torreEmPosicionamento it == Nothing =
        it { creditos = creditos it - 50,
             torreEmPosicionamento = Just (Torre (0, 0) 10 2 1 2 0 (Projetil Fogo (Finita 3))) }
    | otherwise = it

-- Compra de Torre Tipo 2 (custo 100 créditos)
reageEventos (EventKey (Char '2') Down _ _) it
    | creditos it >= 100 && torreEmPosicionamento it == Nothing =
        it { creditos = creditos it - 100,
             torreEmPosicionamento = Just (Torre (0, 0) 20 3 2 3 0 (Projetil Gelo (Finita 5))) }
    | otherwise = it

-- Posiciona a Torre (com clique do mouse)

reageEventos (EventKey (MouseButton LeftButton) Down _ (x, y)) it =
    case torreEmPosicionamento it of
        Just torre ->
            let
                -- Ajusta o clique deslocando 25 unidades para a esquerda
                xCorrigido = x - 25
                yCorrigido = y 
                -- Calcula a posição ajustada para coluna e linha
                coluna = round ((xCorrigido + (tamanhoBloco * fromIntegral (length (head (mapa it))) / 2)) / tamanhoBloco - 0.5)
                linha = round (((tamanhoBloco * fromIntegral (length (mapa it)) / 2) - yCorrigido) / tamanhoBloco - 0.5)
            in 
                if posicaoValida (mapa it) linha coluna && (mapa it !! linha !! coluna == Relva)
                  then it { torres = torres it ++ [torre { posicaoTorre = (fromIntegral coluna, fromIntegral linha) }],
                            torreEmPosicionamento = Nothing }
                  else it -- Não posiciona se a posição não for válida
        Nothing -> it -- Nenhuma torre em posicionamento


-- Ignora outros eventos
reageEventos _ it = it

