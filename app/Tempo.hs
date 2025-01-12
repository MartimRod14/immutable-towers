module Tempo where

import LI12425 (Mapa, Torre(..), Posicao, Inimigo(..), Portal(..), posicaoPortal, ondasPortal, Onda(..), inimigosOnda, cicloOnda, tempoOnda, entradaOnda, inimigosJogo, portaisJogo, torresJogo, Base(..), baseJogo, vidaBase)

import ImmutableTowers (ImmutableTowers (..), EstadoJogo(..))
import LI12425 (Tempo) 
import Tarefa3 
import Tarefa1 
import Tarefa2 
import Data.List (minimumBy)
import Data.Function (on)



-- VERSAO CORRETA QB
-- Atualiza o estado do jogo com base no tempo decorrido

reageTempo :: Tempo -> ImmutableTowers -> ImmutableTowers
reageTempo tempo it
    | estadoJogo it /= JogoAtivo = it
    | otherwise =
        let 
            jogoAtualizado = atualizaJogo tempo (jogoAtual it) { torresJogo = torres it }
            novosCreditos = creditosBase (baseJogo jogoAtualizado)
            jogoPerdido = perdeuJogo jogoAtualizado
            jogoGanho = ganhouJogo jogoAtualizado
            (x, y) = posicaoBase (baseJogo jogoAtualizado) -- Extrai coordenadas
        in 
            if jogoPerdido
                then it { jogoAtual = jogoAtualizado, estadoJogo = Fim False }
                else if jogoGanho
                    then it { jogoAtual = jogoAtualizado, estadoJogo = Fim True }
                    else it { jogoAtual = jogoAtualizado
                            , creditos = novosCreditos
                            , torres = torresJogo jogoAtualizado
                            , basePosition = (round x, round y) -- Conversão correta
                            }


{- NAO APAGUES!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
reageTempo :: Tempo -> ImmutableTowers -> ImmutableTowers
reageTempo tempo it
    | estadoJogo it == JogoAtivo =
        let 
            -- Atualiza o jogo com base no tempo
            jogoAtualizado = atualizaJogo tempo (jogoAtual it)

            -- Atualiza estado de vitória ou derrota
            jogoPerdido = perdeuJogo jogoAtualizado
            jogoGanho = ganhouJogo jogoAtualizado
        in 
            if jogoPerdido
                then it { jogoAtual = jogoAtualizado, estadoJogo = Fim False } -- Derrota
                else if jogoGanho
                    then it { jogoAtual = jogoAtualizado, estadoJogo = Fim True } -- Vitória
                    else it { jogoAtual = jogoAtualizado,
                              creditos = creditosBase (baseJogo jogoAtualizado)
                            }
    | otherwise = it -- Se o jogo não está ativo, não faz nada
-}



moveInimigo :: Mapa -> Posicao -> Inimigo -> Inimigo
moveInimigo mapa base inimigo@(Inimigo (x, y) _ vida vel ataque butim efeitos)
  -- Força o inimigo a mover-se diretamente para a base se estiver suficientemente próximo
  | distancia (x, y) base <= vel = inimigo { posicaoInimigo = base }
  -- Movimento normal para posições válidas
  | otherwise =
      let proximos = adjacentes (x, y)
          valido = filter (\(nx, ny) -> posicaoValida mapa (floor ny) (floor nx) && posicaoSobreTerra mapa (nx, ny)) proximos
          melhor = escolherMelhorPosicao valido base
      in case melhor of
          Just (nx, ny) -> inimigo { posicaoInimigo = moverGradualmente (x, y) (nx, ny) vel }
          Nothing -> inimigo -- Sem movimentos válidos, mantém posição
  where
    -- Seleciona a posição mais próxima da base
    escolherMelhorPosicao :: [Posicao] -> Posicao -> Maybe Posicao
    escolherMelhorPosicao [] _ = Nothing
    escolherMelhorPosicao posicoes destino =
      Just $ minimumBy (compare `on` (`distancia` destino)) posicoes

    -- Movimenta o inimigo gradualmente em direção ao destino
    moverGradualmente :: Posicao -> Posicao -> Float -> Posicao
    moverGradualmente (x1, y1) (x2, y2) vel =
      let dx = x2 - x1
          dy = y2 - y1
          dist = sqrt (dx^2 + dy^2)
          fator = min 1 (vel / dist)
      in (x1 + dx * fator, y1 + dy * fator)

    -- Calcula a distância euclidiana
    distancia (x1, y1) (x2, y2) = sqrt ((x2 - x1)^2 + (y2 - y1)^2)



