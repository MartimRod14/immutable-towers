{-# OPTIONS_GHC -Wno-overlapping-patterns #-}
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
import Tarefa1 (posicaoValida, validaSobreposicaoTorres)



reageEventos :: Event -> ImmutableTowers -> ImmutableTowers

-- Inicia o jogo
reageEventos (EventKey (SpecialKey KeyEnter) Down _ _) it
    | estadoJogo it == Menu = it { estadoJogo = MenuDificuldade }

-- Seleciona dificuldade Fácil
reageEventos (EventKey (Char '1') Down _ _) it
    | estadoJogo it == MenuDificuldade =
        it { estadoJogo = JogoAtivo, jogoAtual = inicializaJogo Facil, dificuldade = Facil }

-- Seleciona dificuldade Média
reageEventos (EventKey (Char '2') Down _ _) it
    | estadoJogo it == MenuDificuldade =
        it { estadoJogo = JogoAtivo, jogoAtual = inicializaJogo Medio, dificuldade = Medio }

-- Seleciona dificuldade Difícil
reageEventos (EventKey (Char '3') Down _ _) it
    | estadoJogo it == MenuDificuldade =
        it { estadoJogo = JogoAtivo, jogoAtual = inicializaJogo Dificil, dificuldade = Dificil }


-- Encerra o jogo
reageEventos (EventKey (SpecialKey KeyEsc) Down _ _) it =
    it { estadoJogo = Fim False }

reageEventos (EventKey (SpecialKey KeyEnter) Down _ _) it 
    | estadoJogo it == Fim True || estadoJogo it == Fim False =
        it { estadoJogo = Menu } -- voltar ao menu

reageEventos (EventKey (SpecialKey KeyEsc) Down _ _) it 
    | estadoJogo it == Fim True || estadoJogo it == Fim False =
        error "Jogo Encerrado" -- sai do jogo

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


-- Voltar ao menu inicial no estado de fim ao pressionar 'V'
reageEventos (EventKey (Char 'v') Down _ _) it
    | estadoJogo it == Fim True || estadoJogo it == Fim False =
        it { estadoJogo = Menu
           , jogoAtual = jogoInicial
           , torres = []
           , portais = map posicaoPortal (portaisJogo jogoInicial) 
           , creditos = creditosBase (baseJogo jogoInicial)
           }

-- Posiciona a Torre (com clique do mouse)


reageEventos (EventKey (MouseButton LeftButton) Down _ (x, y)) it =
    case torreEmPosicionamento it of
        Just torre ->
            let
                -- Número de linhas e colunas no mapa
                numLinhas = length (mapa it)
                numColunas = length (head (mapa it))

                -- Coordenadas do canto superior esquerdo do mapa
                mapaInicioX = - (fromIntegral numColunas * tamanhoBloco) / 2 + offsetMapaX
                mapaInicioY = (fromIntegral numLinhas * tamanhoBloco) / 2 + offsetMapaY

                -- Ajusta o clique para obter a posição relativa ao mapa
                xRelativo = x - mapaInicioX
                yRelativo = mapaInicioY - y

                -- Determina a linha e a coluna no mapa
                coluna = floor (xRelativo / tamanhoBloco)
                linha = floor (yRelativo / tamanhoBloco)

                -- Nova posição da torre
                novaTorre = torre { posicaoTorre = (fromIntegral coluna, fromIntegral linha) }
                novasTorres = torres it ++ [novaTorre]
            in 
                if posicaoValida (mapa it) linha coluna 
                   && (mapa it !! linha !! coluna == Relva) 
                   && validaSobreposicaoTorres novasTorres -- Verifica sobreposição
                  then it { torres = novasTorres, torreEmPosicionamento = Nothing }
                  else it -- Não posiciona se a posição for inválida ou sobreposta
        Nothing -> it -- Nenhuma torre em posicionamento
    where 
        offsetMapaX = 150
        offsetMapaY = -125




-- Ignora outros eventos
reageEventos _ it = it