{-|
Module      : Tarefa3
Description : Mecânica do Jogo
Copyright   : Pedro Miguel de Abreu Argainha <a104351@alunos.uminho.pt>
              Martim Amaral Silva Monteiro Rodrigues <a107320@alunos.uminho.pt


Módulo para a realização da Tarefa 3 de LI1 em 2024/25.
-}

module Tarefa3 where

import Data.List (minimumBy) -- Para usar minimumBy
import Data.Function (on)    -- Para usar on
import LI12425
import Tarefa1
import Tarefa2 ( atingeInimigo, inimigosNoAlcance, distancia ) 
import Data.Maybe

{-|
Atualiza o estado do jogo ao longo de um intervalo de tempo.

== __Descrição:__
A função processa as seguintes atualizações no estado do jogo:
1. __Disparo de torres__: As torres disparam projéteis nos inimigos dentro de seu alcance, aplicando danos e efeitos.
2. __Movimento dos inimigos__: Os inimigos se deslocam em direção à base.
3. __Atualização dos portais__: Os portais lançam novos inimigos, conforme suas ondas ativas.
4. __Créditos e dano à base__: Os créditos da base são atualizados ao eliminar inimigos, e o dano é aplicado quando inimigos atingem a base.

A função é executada recursivamente enquanto houver tempo a ser processado.

== __Exemplo de utilização:__
>>> let jogoInicial = Jogo {torresJogo = [...], inimigosJogo = [...], baseJogo = ..., portaisJogo = [...], mapaJogo = ..., ...}
>>> let jogoAtualizado = atualizaJogo 1.0 jogoInicial
>>> jogoAtualizado
<Jogo atualizado com base no tempo 1.0>

== __Parâmetros:__
- `tempo`: Intervalo de tempo para processar o estado do jogo.
- `jogo`: Estado atual do jogo.

== __Retorno:__
Um novo estado de jogo atualizado após o intervalo de tempo.

== __Notas:__
- Se o tempo fornecido for igual a zero, o estado do jogo não é alterado.
- As torres, portais, e inimigos são atualizados em sincronia com o tempo fornecido.
- Créditos e dano à base são ajustados conforme as ações dos inimigos e torres.

-}
atualizaJogo :: Tempo -> Jogo -> Jogo   
atualizaJogo tempo jogo
    | tempo == 0 = jogo
    | otherwise =
        let 
            (torresAtualizadas, inimigosAtualizados) = atualizaTorres tempo (torresJogo jogo) (inimigosJogo jogo)
            (portaisAtualizados, novosInimigos) = atualizaPortais tempo (portaisJogo jogo) inimigosAtualizados
            inimigosComMovimento = map (moveInimigo (mapaJogo jogo) (posicaoBase (baseJogo jogo))) novosInimigos
            jogoComInimigosAtualizados = atualizaInimigos tempo jogo { inimigosJogo = inimigosComMovimento }
            jogoFinal = atualizaCreditos jogoComInimigosAtualizados
        in 
            jogoFinal 
                { torresJogo = torresAtualizadas
                , portaisJogo = portaisAtualizados
                }

{-|
Move um inimigo em direção à base, considerando o mapa, os efeitos ativos e o terreno.

== __Descrição:__
A função calcula a nova posição de um inimigo em direção à base com base na velocidade ajustada pelos efeitos ativos. O movimento ocorre em passos graduais, considerando as adjacências válidas no mapa. Caso a distância entre o inimigo e a base seja menor ou igual à velocidade ajustada, o inimigo é movido diretamente para a base.

== __Comportamento:__
1. Calcula a velocidade ajustada do inimigo com base nos projéteis ativos.
2. Filtra posições adjacentes válidas:
   - A posição deve estar dentro do mapa.
   - A posição deve ser sobre terreno do tipo 'Terra'.
3. Seleciona a melhor posição adjacente mais próxima da base.
4. Move o inimigo gradualmente para a posição selecionada.

== __Exemplo de utilização:__
>>> let mapa = [[Terra, Terra], [Relva, Terra]]
>>> let base = (1, 1)
>>> let inimigo = Inimigo {posicaoInimigo = (0, 0), velocidadeInimigo = 1.0, projeteisInimigo = [], ...}
>>> moveInimigo mapa base inimigo
Inimigo {posicaoInimigo = (1, 0), ...}

>>> let inimigoChegando = Inimigo {posicaoInimigo = (0.9, 0.9), velocidadeInimigo = 1.0, ...}
>>> moveInimigo mapa base inimigoChegando
Inimigo {posicaoInimigo = (1, 1), ...}
-}
moveInimigo :: Mapa -> Posicao -> Inimigo -> Inimigo
moveInimigo mapa base inimigo@(Inimigo (x, y) _ _ vel _ _ _)
  | distancia (x, y) base <= velocidadeAjustada = inimigo { posicaoInimigo = base }
  | otherwise =
      let proximos = adjacentes (x, y)
          valido = filter (\(nx, ny) -> posicaoValida mapa (floor ny) (floor nx) && posicaoSobreTerra mapa (nx, ny)) proximos
          melhor = escolherMelhorPosicao valido base
      in case melhor of
          Just (nx, ny) -> inimigo { posicaoInimigo = moverGradualmente (x, y) (nx, ny) velocidadeAjustada }
          Nothing -> inimigo -- Sem movimentos válidos, mantém posição
  where
    velocidadeAjustada = ajustaVelocidade (projeteisInimigo inimigo) vel
    -- | Seleciona a posição mais próxima da base
    escolherMelhorPosicao :: [Posicao] -> Posicao -> Maybe Posicao
    escolherMelhorPosicao [] _ = Nothing
    escolherMelhorPosicao posicoes destino =
      Just $ minimumBy (compare `on` (`distancia` destino)) posicoes

{-|
Move um inimigo gradualmente em direção a uma posição alvo.

== __Descrição:__
A função calcula uma nova posição intermediária entre a posição atual e a posição alvo, respeitando a velocidade máxima do inimigo. Se a distância até a posição alvo for menor ou igual à velocidade, o inimigo é movido diretamente para o alvo.

== __Exemplo de utilização:__
>>> moverGradualmente (0, 0) (3, 4) 2.0
(1.2, 1.6)

>>> moverGradualmente (0, 0) (3, 4) 5.0
(3, 4)
-}
moverGradualmente :: Posicao -> Posicao -> Float -> Posicao
moverGradualmente (x1, y1) (x2, y2) vel
    | dist == 0 = (x2, y2)
    | otherwise =
        let fator = min 1 (vel / dist)
            nx = x1 + fator * dx
            ny = y1 + fator * dy
        in (nx, ny)
  where
    dx = x2 - x1
    dy = y2 - y1
    dist = sqrt (dx**2 + dy**2)

{-|
Atualiza o estado das torres e dos inimigos ao longo de um intervalo de tempo.

== __Descrição:__
A função realiza as seguintes atualizações para cada torre:
1. Identifica os inimigos que estão no alcance da torre.
2. Aplica dano e efeitos aos inimigos, caso a torre esteja pronta para disparar.
3. Atualiza o tempo de espera (ciclo) da torre, ajustando-o conforme necessário.

As atualizações são realizadas recursivamente para todas as torres na lista, retornando uma lista atualizada de torres e inimigos.

== __Comportamento:__
1. Se a torre está pronta para disparar e há inimigos no alcance:
   - O dano e os efeitos da torre são aplicados aos inimigos.
   - O tempo de espera da torre é reiniciado de acordo com o seu ciclo.
2. Se a torre não está pronta para disparar:
   - O tempo restante até o próximo disparo é reduzido pelo intervalo de tempo fornecido.
3. Inimigos fora do alcance da torre permanecem inalterados.

== __Exemplo de utilização:__
>>> let torre = Torre {alcanceTorre = 5.0, tempoTorre = 0, cicloTorre = 2.0, ...}
>>> let inimigos = [Inimigo {posicaoInimigo = (1, 1), vidaInimigo = 100, ...}]
>>> atualizaTorres 1.0 [torre] inimigos
([Torre {tempoTorre = 2.0, ...}], [Inimigo {posicaoInimigo = (1, 1), vidaInimigo = 90, ...}])

>>> let torreNaoPronta = Torre {alcanceTorre = 5.0, tempoTorre = 1.0, cicloTorre = 2.0, ...}
>>> atualizaTorres 1.0 [torreNaoPronta] inimigos
([Torre {tempoTorre = 0.0, ...}], [Inimigo {posicaoInimigo = (1, 1), vidaInimigo = 100, ...}])
-}
atualizaTorres :: Tempo -> [Torre] -> [Inimigo] -> ([Torre], [Inimigo])
atualizaTorres _ [] inimigos = ([], inimigos)
atualizaTorres tempo (torre:restoTorres) inimigos =
    let 
        inimigosAlvo = inimigosNoAlcance torre inimigos
        inimigosAtualizados
            | tempoTorre torre <= tempo && not (null inimigosAlvo) =
                map (\i -> if i `elem` inimigosAlvo then atingeInimigo torre i else i) inimigos
            | otherwise = inimigos
        torreAtualizada
            | tempoTorre torre > tempo = torre { tempoTorre = tempoTorre torre - tempo }
            | tempoTorre torre <= 0 && not (null inimigosAlvo) = torre { tempoTorre = cicloTorre torre }
            | otherwise = torre { tempoTorre = max 0 (tempoTorre torre - tempo) }
        (outrasTorres, inimigosFinal) = atualizaTorres tempo restoTorres inimigosAtualizados
    in 
        (torreAtualizada : outrasTorres, inimigosFinal)

{-|
Atualiza a vida de um inimigo ao ser atingido por uma torre.

== __Descrição:__
A função reduz a vida do inimigo com base no dano causado pela torre. 
Se o dano for maior ou igual à vida atual do inimigo, sua vida é reduzida a zero.

== __Exemplo de utilização:__
>>> let torre = Torre {danoTorre = 10, ...}
>>> let inimigo = Inimigo {vidaInimigo = 50, ...}
>>> atualizaInimigo torre inimigo
Inimigo {vidaInimigo = 40, ...}

>>> let inimigoMorto = Inimigo {vidaInimigo = 5, ...}
>>> atualizaInimigo torre inimigoMorto
Inimigo {vidaInimigo = 0, ...}
-}
atualizaInimigo :: Torre -> Inimigo -> Inimigo
atualizaInimigo torre inimigo =
    let danoAplicado = danoTorre torre
        vidaRestante = max 0 (vidaInimigo inimigo - danoAplicado)
    in inimigo { vidaInimigo = vidaRestante }

{-|
Processa os inimigos ao longo do tempo, atualizando suas posições, efeitos ativos e interações com a base.

== __Descrição:__
A função atualiza o estado dos inimigos no jogo ao longo de um intervalo de tempo. As atualizações incluem:
1. Processamento do movimento dos inimigos em direção à base.
2. Aplicação de efeitos ativos nos inimigos.
3. Determinação do dano causado à base pelos inimigos que a alcançaram.
4. Créditos ganhos pela eliminação de inimigos.

== __Comportamento:__
1. Inimigos que atingem a base causam dano e são removidos do jogo.
2. A vida da base é reduzida de acordo com o dano acumulado dos inimigos que a atingiram.
3. Créditos são ganhos ao eliminar inimigos.

== __Exemplo de utilização:__
>>> let jogo = Jogo {inimigosJogo = [...], baseJogo = Base {vidaBase = 100, creditosBase = 50, ...}, ...}
>>> let jogoAtualizado = atualizaInimigos 1.0 jogo
>>> jogoAtualizado
<Jogo atualizado com inimigos processados e base ajustada>

== __Parâmetros:__
- `tempo`: Intervalo de tempo para processar o estado dos inimigos.
- `jogo`: Estado atual do jogo.

== __Retorno:__
Um novo estado de jogo com os inimigos e a base atualizados.
-}
atualizaInimigos :: Tempo -> Jogo -> Jogo
atualizaInimigos tempo jogo@Jogo { inimigosJogo, baseJogo } =
    let 
        basePos = posicaoBase baseJogo
        (inimigosRestantes, danoBase, creditosGanhos) = processaInimigos tempo inimigosJogo basePos
        novaBase = baseJogo 
            { vidaBase = max 0 (vidaBase baseJogo - fromIntegral danoBase)
            , creditosBase = creditosBase baseJogo + creditosGanhos }
    in 
        jogo { inimigosJogo = inimigosRestantes, baseJogo = novaBase }

{-|
Calcula e aplica os créditos obtidos pela eliminação de inimigos.

== __Descrição:__
A função verifica todos os inimigos eliminados (vida menor ou igual a zero) e soma o valor total de seus butins. 
Os créditos obtidos são adicionados à base do jogador.

== __Comportamento:__
1. Inimigos eliminados são identificados pela condição `vidaInimigo <= 0`.
2. O butim de cada inimigo eliminado é somado e adicionado aos créditos da base.

== __Exemplo de utilização:__
>>> let jogo = Jogo {inimigosJogo = [Inimigo {vidaInimigo = 0, butimInimigo = 50, ...}, Inimigo {vidaInimigo = 10, ...}], baseJogo = Base {creditosBase = 100, ...}, ...}
>>> atualizaCreditos jogo
<Jogo com base ajustada para 150 créditos>

>>> let jogoSemEliminados = Jogo {inimigosJogo = [Inimigo {vidaInimigo = 10, ...}], baseJogo = Base {creditosBase = 100, ...}, ...}
>>> atualizaCreditos jogoSemEliminados
<Jogo com base inalterada>
-}
atualizaCreditos :: Jogo -> Jogo
atualizaCreditos jogo@Jogo { inimigosJogo, baseJogo } =
    let 
        inimigosEliminados = filter (\i -> vidaInimigo i <= 0) inimigosJogo
        creditosGanhos = sum (map butimInimigo inimigosEliminados)
        novaBase = baseJogo { creditosBase = creditosBase baseJogo + creditosGanhos }
    in 
        jogo { baseJogo = novaBase }

{-|
Atualiza a posição de um inimigo aplicando os efeitos ativos.

== __Descrição:__
A função calcula o deslocamento de um inimigo ao longo de um intervalo de tempo, considerando os efeitos ativos que podem alterar sua velocidade. A nova posição do inimigo é determinada com base na direção e na velocidade ajustada.

== __Comportamento:__
1. Se o tempo for zero, o inimigo não se move.
2. A velocidade do inimigo é ajustada pelos efeitos ativos.
3. O deslocamento é calculado com base no tempo e na velocidade ajustada.
4. A posição do inimigo é atualizada de acordo com o deslocamento.

== __Exemplo de utilização:__
>>> let inimigo = Inimigo {posicaoInimigo = (0, 0), direcaoInimigo = Sul, velocidadeInimigo = 1.0, projeteisInimigo = [], ...}
>>> aplicaMovimentoInimigo 1.0 inimigo
Inimigo {posicaoInimigo = (0, 1.0), ...}

>>> let inimigoComEfeito = Inimigo {posicaoInimigo = (0, 0), direcaoInimigo = Sul, velocidadeInimigo = 1.0, projeteisInimigo = [Projetil {tipoProjetil = Resina, ...}], ...}
>>> aplicaMovimentoInimigo 1.0 inimigoComEfeito
Inimigo {posicaoInimigo = (0, 0.5), ...}
-}
aplicaMovimentoInimigo :: Tempo -> Inimigo -> Inimigo
aplicaMovimentoInimigo tempo inimigo
    | tempo == 0 = inimigo -- Sem movimento
    | otherwise =
        let 
            velocidadeAjustada = ajustaVelocidade (projeteisInimigo inimigo) (velocidadeInimigo inimigo)
            deslocamento = tempo * velocidadeAjustada
            novaPosicao = calculaNovaPosicao (posicaoInimigo inimigo) (direcaoInimigo inimigo) deslocamento
        in inimigo { posicaoInimigo = novaPosicao }

{-|
Ajusta a velocidade do inimigo com base nos efeitos provocados por projéteis ativos.

== __Descrição:__
A função aplica as seguintes regras para ajustar a velocidade do inimigo:
1. Se o inimigo estiver sob o efeito de um projétil do tipo 'Gelo', sua velocidade é reduzida a zero.
2. Se o inimigo estiver sob o efeito de um projétil do tipo 'Resina', sua velocidade é reduzida em 30%.
3. A velocidade mínima é limitada a 10% da velocidade original, exceto no caso de 'Gelo'.

== __Comportamento:__
- 'Gelo' prevalece sobre outros efeitos e zera a velocidade.
- A redução de velocidade pela 'Resina' é aplicada apenas uma vez.
- Velocidades muito baixas são limitadas a 10% da velocidade original, exceto no caso de 'Gelo'.

== __Exemplo de utilização:__
>>> ajustaVelocidade [Projetil {tipoProjetil = Gelo, ...}] 1.0
0.0

>>> ajustaVelocidade [Projetil {tipoProjetil = Resina, ...}] 1.0
0.7

>>> ajustaVelocidade [] 1.0
1.0
-}
ajustaVelocidade :: [Projetil] -> Float -> Float 
ajustaVelocidade projeteis velocidade =
    let
        -- Verifica se há algum projétil Gelo
        temGelo = any (\p -> tipoProjetil p == Gelo) projeteis
        
        -- Aplica o efeito da Resina apenas uma vez
        aplicouResina = any (\p -> tipoProjetil p == Resina) projeteis
        
        -- Ajusta a velocidade
        velocidadeAjustada = if aplicouResina then velocidade * 0.7 else velocidade
    in 
        if temGelo
            then 0 -- Gelo prevalece e zera a velocidade
            else max (velocidade * 0.1) velocidadeAjustada -- Limita a velocidade mínima a 10% da original

{-|
Aplica dano contínuo ao inimigo com base nos projéteis ativos e no intervalo de tempo.

== __Descrição:__
A função reduz a vida do inimigo ao longo de um intervalo de tempo, considerando os efeitos dos projéteis ativos. O dano é acumulado para projéteis do tipo 'Fogo', enquanto outros tipos de projéteis (como 'Resina' e 'Gelo') não causam dano contínuo.

== __Comportamento:__
- 'Fogo': Aplica dano contínuo proporcional ao tempo.
- 'Resina': Não causa dano contínuo.
- 'Gelo': Não causa dano contínuo, mas afeta a velocidade (gerenciado em outra função).

== __Exemplo de utilização:__
>>> aplicaDanoContinuo [Projetil {tipoProjetil = Fogo, ...}] 100 1.0
99.0

>>> aplicaDanoContinuo [Projetil {tipoProjetil = Fogo, ...}, Projetil {tipoProjetil = Fogo, ...}] 100 1.0
98.0

>>> aplicaDanoContinuo [Projetil {tipoProjetil = Resina, ...}] 100 1.0
100.0
-}
aplicaDanoContinuo :: [Projetil] -> Float -> Tempo -> Float
aplicaDanoContinuo [] vida _ = vida
aplicaDanoContinuo (p:ps) vida tempo =
    let dano = case tipoProjetil p of
                 Fogo   -> tempo * 1 -- Dano contínuo por fogo
                 Resina -> 0 -- Resina não causa dano
                 Gelo   -> 0 -- Gelo apenas reduz velocidade
    in aplicaDanoContinuo ps (max 0 (vida - dano)) tempo

{-|
Calcula a nova posição de um inimigo com base na sua direção e deslocamento.

== __Descrição:__
A função determina a nova posição de um inimigo ao longo de uma direção específica (Norte, Sul, Este, ou Oeste) e deslocamento fornecido.

== __Exemplo de utilização:__
>>> calculaNovaPosicao (0, 0) Norte 1.0
(0.0, 1.0)

>>> calculaNovaPosicao (1, 1) Oeste 0.5
(0.5, 1.0)
-}
calculaNovaPosicao :: Posicao -> Direcao -> Float -> Posicao
calculaNovaPosicao (x, y) direcao deslocamento = case direcao of 
    Norte -> (x, y + deslocamento)
    Sul -> (x, y - deslocamento)
    Este -> (x + deslocamento, y)
    Oeste -> (x - deslocamento, y)

{-|
Processa a lista de inimigos, atualizando seus estados e calculando o dano causado à base e os créditos obtidos pela eliminação de inimigos.

== __Descrição:__
A função realiza as seguintes operações:
1. Verifica se cada inimigo atingiu a base. Caso positivo:
   - Remove o inimigo da lista.
   - Adiciona o dano do inimigo ao total de dano causado à base.
2. Verifica se o inimigo foi eliminado. Caso positivo:
   - Remove o inimigo da lista.
   - Adiciona o valor do butim ao total de créditos obtidos.
3. Caso contrário:
   - Atualiza os projéteis e a vida do inimigo.
   - Mantém o inimigo na lista.

== __Retorno:__
- Uma nova lista de inimigos com os estados atualizados.
- O dano total causado à base pelos inimigos que a atingiram.
- Os créditos obtidos pela eliminação de inimigos.

== __Exemplo de utilização:__
>>> let inimigos = [Inimigo {posicaoInimigo = (0, 0), ataqueInimigo = 10, vidaInimigo = 0, butimInimigo = 50, ...}]
>>> processaInimigos 1.0 inimigos (1, 1)
([], 0, 50)

>>> let inimigoAtingiuBase = Inimigo {posicaoInimigo = (1, 1), ataqueInimigo = 10, vidaInimigo = 100, ...}
>>> processaInimigos 1.0 [inimigoAtingiuBase] (1, 1)
([], 10, 0)
-}
processaInimigos :: Tempo -> [Inimigo] -> Posicao -> ([Inimigo], Int, Int)
processaInimigos _ [] _ = ([], 0, 0)
processaInimigos tempo (i:is) basePos
    | atingiuBase i basePos =
        let (restantes, dano, butim) = processaInimigos tempo is basePos
        in 
           (restantes, dano + round (ataqueInimigo i), butim)
    | foiEliminado i basePos =
        let (restantes, dano, butim) = processaInimigos tempo is basePos
        in 
           (restantes, dano, butim + butimInimigo i)
    | otherwise =
        let projeteisAtualizados = mapMaybe (processaProjetil tempo) (projeteisInimigo i)
            vidaAtualizada = aplicaDanoContinuo projeteisAtualizados (vidaInimigo i) tempo
            inimigoAtualizado = i { projeteisInimigo = projeteisAtualizados, vidaInimigo = max 0 vidaAtualizada }
            (restantes, dano, butim) = processaInimigos tempo is basePos
        in 
           (inimigoAtualizado : restantes, dano, butim)

{-|
Verifica se um inimigo atingiu a base.

== __Descrição:__
A função determina se a posição do inimigo está a uma distância igual ou inferior a `0.1` da posição da base. Isso indica que o inimigo alcançou a base.

== __Exemplo de utilização:__
>>> atingiuBase (Inimigo {posicaoInimigo = (1.0, 1.0), ...}) (1.0, 1.1)
True

>>> atingiuBase (Inimigo {posicaoInimigo = (0.9, 0.9), ...}) (1.0, 1.0)
True

>>> atingiuBase (Inimigo {posicaoInimigo = (0.5, 0.5), ...}) (1.0, 1.0)
False
-}
atingiuBase :: Inimigo -> Posicao -> Bool
atingiuBase Inimigo {posicaoInimigo = (ix, iy)} (bx, by) =
    sqrt ((bx - ix) ** 2 + (by - iy) ** 2) <= 0.1

{-|
Verifica se o inimigo foi eliminado.

== __Descrição:__
A função determina se um inimigo foi eliminado com base nas seguintes condições:
1. A vida do inimigo é menor ou igual a zero.
2. O inimigo não está na mesma posição que a base.

== __Comportamento:__
- Um inimigo é considerado eliminado se a sua vida for zero ou negativa e ele não estiver sobre a base.

== __Exemplo de utilização:__
>>> foiEliminado (Inimigo {vidaInimigo = 0, posicaoInimigo = (0.0, 0.0), ...}) (1.0, 1.0)
True

>>> foiEliminado (Inimigo {vidaInimigo = 10, posicaoInimigo = (1.0, 1.0), ...}) (1.0, 1.0)
False

>>> foiEliminado (Inimigo {vidaInimigo = 0, posicaoInimigo = (1.0, 1.0), ...}) (1.0, 1.0)
False
-}
foiEliminado :: Inimigo -> Posicao -> Bool
foiEliminado Inimigo { vidaInimigo, posicaoInimigo } posicaoBase =
    vidaInimigo <= 0 && posicaoInimigo /= posicaoBase

{-|
Atualiza o estado dos portais e dos inimigos inativos ao longo de um intervalo de tempo.

== __Descrição:__
A função processa a lista de portais e realiza as seguintes operações:
1. Atualiza o estado das ondas de cada portal com base no tempo decorrido.
2. Filtra ondas que já estão ativas (`entradaOnda <= 0`) para lançar inimigos.
3. Gera uma nova lista de inimigos lançados e atualiza as ondas restantes.
4. Atualiza recursivamente os portais restantes, combinando os inimigos lançados.

== __Comportamento:__
1. Ondas ativas são filtradas e processadas para lançar inimigos.
2. Ondas com `entradaOnda > 0` são mantidas inalteradas até o tempo ser atingido.
3. Todos os portais e inimigos lançados são atualizados e retornados.

== __Exemplo de utilização:__
>>> let portal = Portal {ondasPortal = [Onda {entradaOnda = 0, inimigosOnda = [Inimigo {...}], ...}], ...}
>>> atualizaPortais 1.0 [portal] []
([Portal {ondasPortal = [...], ...}], [Inimigo {...}])

>>> let portalSemOndas = Portal {ondasPortal = [], ...}
>>> atualizaPortais 1.0 [portalSemOndas] []
([Portal {ondasPortal = [], ...}], [])
-}
atualizaPortais :: Tempo -> [Portal] -> [Inimigo] -> ([Portal], [Inimigo])
atualizaPortais _ [] inimigosAtivos = ([], inimigosAtivos)
atualizaPortais tempo (portal:restoPortais) inimigosAtivos = 
    let 
        -- Atualiza as ondas do portal 
        ondasAtualizadas = map (atualizaOnda tempo) (ondasPortal portal)

        -- Filtra ondas ativas 
        ondasFiltradas = filter (\onda -> entradaOnda onda <= 0) ondasAtualizadas

        -- Lança inimigos, respeitando o ciclo e tempo de cada onda 
        (inimigosLancados, novasOndas) = foldr processaOnda ([], []) ondasFiltradas

        -- Cria um novo portal com as ondas atualizadas 
        portalAtualizado = portal 
            { ondasPortal = novasOndas ++ filter (\onda -> entradaOnda onda > 0) ondasAtualizadas }

        -- Atualiza o restante dos portais recursivamente
        (outrosPortais, inimigosFinal) = atualizaPortais tempo restoPortais (inimigosAtivos ++ inimigosLancados)
    in 
        (portalAtualizado : outrosPortais, inimigosFinal)

{-|
Atualiza o estado de uma onda com base no tempo decorrido.

== __Descrição:__
A função ajusta o tempo restante para a entrada da onda (`entradaOnda`) e o tempo entre inimigos (`tempoOnda`). Esses valores são decrementados pelo intervalo de tempo fornecido.

== __Comportamento:__
1. Se `entradaOnda` for reduzido a zero ou menos, a onda é ativada.
2. `tempoOnda` é limitado a um valor mínimo de zero.

== __Exemplo de utilização:__
>>> let onda = Onda {entradaOnda = 1.0, tempoOnda = 2.0, ...}
>>> atualizaOnda 0.5 onda
Onda {entradaOnda = 0.5, tempoOnda = 1.5, ...}

>>> let ondaAtiva = Onda {entradaOnda = 0.0, tempoOnda = 1.0, ...}
>>> atualizaOnda 1.0 ondaAtiva
Onda {entradaOnda = -1.0, tempoOnda = 0.0, ...}
-}
atualizaOnda :: Tempo -> Onda -> Onda
atualizaOnda tempo onda =
    onda
      { entradaOnda = entradaOnda onda - tempo,
        tempoOnda = max 0 (tempoOnda onda - tempo) }


{-|
Processa uma onda de inimigos, lançando inimigos se possível e atualizando seu estado.

== __Descrição:__
A função verifica se a onda está pronta para lançar inimigos:
1. Se o tempo da onda (`tempoOnda`) for zero ou menor, e a lista de inimigos da onda não estiver vazia:
   - Lança o próximo inimigo.
   - Atualiza a onda com os inimigos restantes e reinicia o ciclo de tempo.
2. Caso contrário, mantém a onda inalterada.

== __Retorno:__
- Uma lista atualizada de inimigos lançados.
- Uma lista atualizada de ondas restantes.

== __Exemplo de utilização:__
>>> let onda = Onda {inimigosOnda = [Inimigo {...}], tempoOnda = 0, cicloOnda = 2.0, ...}
>>> processaOnda onda ([], [])
([Inimigo {...}], [Onda {inimigosOnda = [], tempoOnda = 2.0, ...}])

>>> let ondaInativa = Onda {inimigosOnda = [], tempoOnda = 1.0, ...}
>>> processaOnda ondaInativa ([], [])
([], [Onda {inimigosOnda = [], tempoOnda = 1.0, ...}])
-}
processaOnda :: Onda -> ([Inimigo], [Onda]) -> ([Inimigo], [Onda])
processaOnda onda (inimigosLancados, novasOndas)
    | tempoOnda onda <= 0 && not (null (inimigosOnda onda)) = 
        let inimigoLancado = head (inimigosOnda onda)
            restantesInimigos = tail (inimigosOnda onda)
            novaOnda = onda { inimigosOnda = restantesInimigos, tempoOnda = cicloOnda onda}
        in (inimigoLancado : inimigosLancados, novaOnda : novasOndas)
    | otherwise = (inimigosLancados, onda : novasOndas)

{-|
Processa um projétil, atualizando sua duração ou removendo-o se sua duração terminou.

== __Descrição:__
A função verifica a duração do projétil:
1. Se a duração for finita e menor ou igual ao tempo decorrido, o projétil é removido.
2. Se a duração for finita, ela é reduzida pelo tempo decorrido.
3. Se a duração for infinita, o projétil permanece inalterado.

== __Retorno:__
- `Nothing` se o projétil tiver expirado.
- `Just Projetil` com a duração atualizada, caso contrário.

== __Exemplo de utilização:__
>>> let projetil = Projetil {duracaoProjetil = Finita 1.0, ...}
>>> processaProjetil 0.5 projetil
Just Projetil {duracaoProjetil = Finita 0.5, ...}

>>> let projetilExpirado = Projetil {duracaoProjetil = Finita 0.5, ...}
>>> processaProjetil 1.0 projetilExpirado
Nothing

>>> let projetilInfinito = Projetil {duracaoProjetil = Infinita, ...}
>>> processaProjetil 1.0 projetilInfinito
Just Projetil {duracaoProjetil = Infinita, ...}
-}
processaProjetil :: Tempo -> Projetil -> Maybe Projetil
processaProjetil tempo projetil =
    case duracaoProjetil projetil of
        Finita d | d <= tempo -> Nothing
        Finita d -> Just projetil { duracaoProjetil = Finita (d - tempo) }
        Infinita -> Just projetil


