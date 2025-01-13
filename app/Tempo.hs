module Tempo where
import LI12425
import ImmutableTowers (ImmutableTowers (..), EstadoJogo(..))
import Tarefa3 
import Tarefa2 

{-|
Atualiza o estado do jogo com base no tempo decorrido.

== __Descrição:__
A função verifica o estado atual do jogo e, se ele estiver ativo (`JogoAtivo`), realiza as seguintes atualizações:
1. Processa o tempo no jogo, atualizando as torres, inimigos, base e portais.
2. Verifica se o jogo foi ganho ou perdido.
3. Ajusta os créditos, posição da base e estado das torres.

Se o jogo não estiver ativo, o estado do jogo é mantido inalterado.

== __Comportamento:__
1. Se o jogo for perdido (`perdeuJogo`), altera o estado para `Fim False`.
2. Se o jogo for ganho (`ganhouJogo`), altera o estado para `Fim True`.
3. Caso contrário, atualiza o jogo em andamento com os novos valores processados.

== __Parâmetros:__
- `tempo`: Intervalo de tempo decorrido para atualizar o jogo.
- `it`: Estado atual do jogo (`ImmutableTowers`).

== __Retorno:__
Um novo estado do jogo com as atualizações realizadas com base no tempo.
-}
reageTempo :: Tempo -> ImmutableTowers -> ImmutableTowers
reageTempo tempo it
    | estadoJogo it == JogoAtivo = 
        let 
            jogoAtualizado = atualizaJogo tempo (jogoAtual it) { torresJogo = torres it }
            novosCreditos = creditosBase (baseJogo jogoAtualizado)
            jogoPerdido = perdeuJogo jogoAtualizado
            jogoGanho = ganhouJogo jogoAtualizado
            (x, y) = posicaoBase (baseJogo jogoAtualizado)
        in 
            if jogoPerdido
                then it { jogoAtual = jogoAtualizado, estadoJogo = Fim False }
                else if jogoGanho
                    then it { jogoAtual = jogoAtualizado, estadoJogo = Fim True }
                    else it { jogoAtual = jogoAtualizado
                            , creditos = novosCreditos
                            , torres = torresJogo jogoAtualizado
                            , basePosition = (round x, round y)
                            }
    | otherwise = it -- Caso o jogo não esteja ativo, mantém o estado atual


