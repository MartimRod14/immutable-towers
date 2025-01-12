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
import Debug.Trace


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




moveInimigo :: Mapa -> Posicao -> Inimigo -> Inimigo
moveInimigo mapa base inimigo@(Inimigo (x, y) direcao vida vel ataque butim efeitos)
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
        -- Seleciona a posição mais próxima da base
    escolherMelhorPosicao :: [Posicao] -> Posicao -> Maybe Posicao
    escolherMelhorPosicao [] _ = Nothing
    escolherMelhorPosicao posicoes destino =
      Just $ minimumBy (compare `on` (`distancia` destino)) posicoes

-- Movimenta o inimigo gradualmente em direção ao destino
moverGradualmente :: Posicao -> Posicao -> Float -> Posicao
moverGradualmente (x1, y1) (x2, y2) vel
    | distancia == 0 = (x2, y2)
    | otherwise =
        let fator = min 1 (vel / distancia)
            nx = x1 + fator * dx
            ny = y1 + fator * dy
        in (nx, ny)
  where
    dx = x2 - x1
    dy = y2 - y1
    distancia = sqrt (dx^2 + dy^2)

atualizaTorres :: Tempo -> [Torre] -> [Inimigo] -> ([Torre], [Inimigo])
atualizaTorres tempo [] inimigos = ([], inimigos)
atualizaTorres tempo (torre:restoTorres) inimigos =
    let 
        inimigosAlvo = inimigosNoAlcance torre inimigos
        inimigosAtualizados
            | tempoTorre torre <= tempo && not (null inimigosAlvo) =
                map (\i -> if i `elem` inimigosAlvo then atingeInimigo torre i else i) inimigos
            | otherwise = inimigos

        torreAtualizada
            | tempoTorre torre > tempo = torre { tempoTorre = tempoTorre torre - tempo }
            | tempoTorre torre <= tempo && not (null inimigosAlvo) = torre { tempoTorre = cicloTorre torre }
            | otherwise = torre

        (outrasTorres, inimigosFinal) = atualizaTorres tempo restoTorres inimigosAtualizados
    in 
        (torreAtualizada : outrasTorres, inimigosFinal)



atualizaInimigo :: Torre -> Inimigo -> Inimigo
atualizaInimigo torre inimigo =
    let danoAplicado = danoTorre torre
        vidaRestante = max 0 (vidaInimigo inimigo - danoAplicado)
    in inimigo { vidaInimigo = vidaRestante }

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



atualizaCreditos :: Jogo -> Jogo
atualizaCreditos jogo@Jogo { inimigosJogo, baseJogo } =
    let 
        -- Verifica os inimigos eliminados
        inimigosEliminados = filter (\i -> vidaInimigo i <= 0) inimigosJogo

        -- Soma o butim de todos os inimigos eliminados
        creditosGanhos = sum (map butimInimigo inimigosEliminados)

        -- Atualiza os créditos da base
        novaBase = baseJogo { creditosBase = creditosBase baseJogo + creditosGanhos }
    in 
        jogo { baseJogo = novaBase }


-- | Atualiza a posição de um inimigo aplicando efeitos ativos 
aplicaMovimentoInimigo :: Tempo -> Inimigo -> Inimigo
aplicaMovimentoInimigo tempo inimigo
    | tempo == 0 = inimigo -- Sem movimento
    | otherwise =
        let 
            velocidadeAjustada = ajustaVelocidade (projeteisInimigo inimigo) (velocidadeInimigo inimigo)
            deslocamento = tempo * velocidadeAjustada
            novaPosicao = calculaNovaPosicao (posicaoInimigo inimigo) (direcaoInimigo inimigo) deslocamento
        in inimigo { posicaoInimigo = novaPosicao } 


-- | Ajusta a velocidade do inimigo considerando os efeitos ativos
--ajustaVelocidade :: [Projetil] -> Float -> Float 
--ajustaVelocidade [] velocidade = velocidade 
-- ajustaVelocidade (p:ps) velocidade = case tipoProjetil p of 
--    Gelo   -> 0 -- gelo impede movimento 
  --  Resina -> velocidade * 0.7
    --_      -> ajustaVelocidade ps velocidade 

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


aplicaDanoContinuo :: [Projetil] -> Float -> Tempo -> Float
aplicaDanoContinuo [] vida _ = vida
aplicaDanoContinuo (p:ps) vida tempo =
    let dano = case tipoProjetil p of
                 Fogo   -> tempo * 1 -- Dano contínuo por fogo
                 Resina -> 0 -- Resina não causa dano
                 Gelo   -> 0 -- Gelo apenas reduz velocidade
                 _      -> 0
    in aplicaDanoContinuo ps (max 0 (vida - dano)) tempo


-- | Calcula a nova posição do inimigo baseado na direção e na distância 
calculaNovaPosicao :: Posicao -> Direcao -> Float -> Posicao
calculaNovaPosicao (x, y) direcao deslocamento = case direcao of 
    Norte -> (x, y + deslocamento)
    Sul -> (x, y - deslocamento)
    Este -> (x + deslocamento, y)
    Oeste -> (x - deslocamento, y)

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



atingiuBase :: Inimigo -> Posicao -> Bool
atingiuBase Inimigo {posicaoInimigo = (ix, iy)} (bx, by) =
    sqrt ((bx - ix) ** 2 + (by - iy) ** 2) <= 1 -- Verifica se está muito próximo


foiEliminado :: Inimigo -> Posicao -> Bool
foiEliminado Inimigo { vidaInimigo, posicaoInimigo } posicaoBase =
    vidaInimigo <= 0 && posicaoInimigo /= posicaoBase


-- | Atualiza o estado dos portais e inimigos inativos
atualizaPortais :: Tempo -> [Portal] -> [Inimigo] -> ([Portal], [Inimigo])
atualizaPortais _ [] inimigosAtivos = ([], inimigosAtivos)
atualizaPortais tempo (portal:restoPortais) inimigosAtivos = 
    let 
        -- Atualiza as ondas do portal 
        ondasAtualizadas = map (atualizaOnda tempo) (ondasPortal portal)

        -- Filtra ondas ativas 
        ondasAtivas = filter (\onda -> entradaOnda onda <= 0) ondasAtualizadas

        -- Lança inimigos, respeitando o ciclo e tempo de cada onda 
        (inimigosLancados, novasOndas) = foldr processaOnda ([], []) ondasAtivas

        -- Cria um novo portal com as ondas atualizadas 
        portalAtualizado = portal 
            { ondasPortal = novasOndas ++ filter (\onda -> entradaOnda onda > 0) ondasAtualizadas }

        -- Atualiza o restante dos portais recursivamente
        (outrosPortais, inimigosFinal) = atualizaPortais tempo restoPortais (inimigosAtivos ++ inimigosLancados)
    in 
        (portalAtualizado : outrosPortais, inimigosFinal)


-- | Atualiza o estado de uma onda com base no tempo decorrido 
atualizaOnda :: Tempo -> Onda -> Onda
atualizaOnda tempo onda =
    onda
      { entradaOnda = entradaOnda onda - tempo,
        tempoOnda = max 0 (tempoOnda onda - tempo) }

-- | Processa uma onda, lançando inimigos se possível
processaOnda :: Onda -> ([Inimigo], [Onda]) -> ([Inimigo], [Onda])
processaOnda onda (inimigosLancados, novasOndas)
    | tempoOnda onda <= 0 && not (null (inimigosOnda onda)) = 
        let inimigoLancado = head (inimigosOnda onda)
            restantesInimigos = tail (inimigosOnda onda)
            novaOnda = onda { inimigosOnda = restantesInimigos, tempoOnda = cicloOnda onda}
        in (inimigoLancado : inimigosLancados, novaOnda : novasOndas)
    | otherwise = (inimigosLancados, onda : novasOndas)

processaProjetil :: Tempo -> Projetil -> Maybe Projetil
processaProjetil tempo projetil =
    case duracaoProjetil projetil of
        Finita d | d <= tempo -> Nothing
        Finita d -> Just projetil { duracaoProjetil = Finita (d - tempo) }
        Infinita -> Just projetil



