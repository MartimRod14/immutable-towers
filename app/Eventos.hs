module Eventos where

import LI12425 
import Graphics.Gloss.Interface.Pure.Game
    ( Key(MouseButton, SpecialKey, Char),
      KeyState(Down),
      MouseButton(LeftButton),
      SpecialKey(KeyEsc, KeyEnter),
      Event(EventKey) )
import ImmutableTowers
import Desenhar (tamanhoBloco)
import Tarefa1 (posicaoValida)
import Tempo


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
        case lookup 50 (loja it) of
            Just torre ->
                let novaBase = (baseJogo (jogoAtual it)) { creditosBase = creditosBase (baseJogo (jogoAtual it)) - 50 }
                in it { jogoAtual = (jogoAtual it) { baseJogo = novaBase },
                        torreEmPosicionamento = Just torre }
            Nothing -> it -- Caso não encontre a torre

reageEventos (EventKey (Char '2') Down _ _) it
    | creditos it >= 100 && torreEmPosicionamento it == Nothing =
        case lookup 100 (loja it) of
            Just torre ->
                let novaBase = (baseJogo (jogoAtual it)) { creditosBase = creditosBase (baseJogo (jogoAtual it)) - 100 }
                in it { jogoAtual = (jogoAtual it) { baseJogo = novaBase },
                        torreEmPosicionamento = Just torre }
            Nothing -> it -- Caso não encontre a torre

reageEventos (EventKey (Char '3') Down _ _) it
    | creditos it >= 150 && torreEmPosicionamento it == Nothing =
        case lookup 150 (loja it) of
            Just torre ->
                let novaBase = (baseJogo (jogoAtual it)) { creditosBase = creditosBase (baseJogo (jogoAtual it)) - 150 }
                in it { jogoAtual = (jogoAtual it) { baseJogo = novaBase },
                        torreEmPosicionamento = Just torre }
            Nothing -> it



-- Posiciona a Torre (com clique do mouse)

reageEventos (EventKey (MouseButton LeftButton) Down _ (x, y)) it =
    case torreEmPosicionamento it of
        Just torre ->
            let
                xCorrigido = x - 25
                yCorrigido = y
                coluna = round ((xCorrigido + (tamanhoBloco * fromIntegral (length (head (mapa it))) / 2)) / tamanhoBloco - 0.5)
                linha = round (((tamanhoBloco * fromIntegral (length (mapa it)) / 2) - yCorrigido) / tamanhoBloco - 0.5)
                posicaoNova = (fromIntegral coluna, fromIntegral linha)
            in 
                if posicaoValida (mapa it) linha coluna 
                   && (mapa it !! linha !! coluna == Relva)
                   && not (any (\t -> posicaoTorre t == posicaoNova) (torres it)) -- Verifica sobreposição
                then it { torres = torres it ++ [torre { posicaoTorre = posicaoNova }],
                          torreEmPosicionamento = Nothing }
                else it -- Não posiciona se inválido
        Nothing -> it


-- Ignora outros eventos
reageEventos _ it = it