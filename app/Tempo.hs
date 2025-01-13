module Tempo where
import LI12425
import ImmutableTowers (ImmutableTowers (..), EstadoJogo(..))
import Tarefa3 
import Tarefa2 



-- VERSAO CORRETA QB
-- Atualiza o estado do jogo com base no tempo decorrido

reageTempo :: Tempo -> ImmutableTowers -> ImmutableTowers
reageTempo tempo it
    | estadoJogo it == JogoAtivo = 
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
    | otherwise = it -- Caso o jogo não esteja ativo, mantém o estado atual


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






