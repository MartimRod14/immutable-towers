module Tempo where

import LI12425 
import ImmutableTowers (ImmutableTowers (..), EstadoJogo(..))
import LI12425 (Tempo) 
import Tarefa3 (atualizaJogo)

-- Atualiza o estado do jogo com base no tempo decorrido
reageTempo :: Tempo -> ImmutableTowers -> ImmutableTowers
reageTempo tempo it
    | estadoJogo it == JogoAtivo =
        let jogoAtualizado = atualizaJogo tempo (estadoJogoAtual it)
        in it { estadoJogoAtual = jogoAtualizado }
    | otherwise = it
