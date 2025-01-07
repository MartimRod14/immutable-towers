module Tempo where

import LI12425 
import ImmutableTowers (ImmutableTowers (..), EstadoJogo(..))
import LI12425 (Tempo) 
import Tarefa3 (atualizaJogo)
import Tarefa1 (validaTorres)

-- Atualiza o estado do jogo com base no tempo decorrido
reageTempo :: Tempo -> ImmutableTowers -> ImmutableTowers
reageTempo tempo it
    | estadoJogo it == JogoAtivo =
        let jogoAtualizado = atualizaJogo tempo (jogoAtual it)
            torresValidas = validaTorres (mapa it) (torres it)
        in if torresValidas
            then it { jogoAtual = jogoAtualizado}
            else it { estadoJogo = Fim False} -- encerra o jogo se as torres não forem válidas
    | otherwise = it
