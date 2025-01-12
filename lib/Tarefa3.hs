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
    | tempo == 0 = jogo -- Retorna o jogo sem alterações
    | otherwise =
        let 
            -- Atualiza as torres e os inimigos atingidos por elas
            (torresAtualizadas, inimigosAtualizados) = atualizaTorres (torresJogo jogo) (inimigosJogo jogo)

            -- Atualiza os portais e gera novos inimigos
            (portaisAtualizados, novosInimigos) = atualizaPortais tempo (portaisJogo jogo) inimigosAtualizados

            -- Movimenta os inimigos pelo mapa
            inimigosMovimentados = map (moveInimigo (mapaJogo jogo) (posicaoBase (baseJogo jogo))) novosInimigos

            -- Atualiza a base com o dano recebido pelos inimigos
            jogoComInimigosAtualizados = atualizaInimigos tempo jogo { inimigosJogo = inimigosMovimentados }

            -- Calcula os créditos com base nos inimigos eliminados por torres
            jogoFinal = atualizaCreditos jogoComInimigosAtualizados
        in 
            jogoFinal 
                { torresJogo = torresAtualizadas
                , portaisJogo = portaisAtualizados
                }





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
moverGradualmente (x1, y1) (x2, y2) vel
    | distancia == 0 =
        trace ("Já na posição: " ++ show (x2, y2)) (x2, y2)
    | otherwise =
        let fator = min 1 (vel / distancia)
            nx = x1 + fator * dx
            ny = y1 + fator * dy
        in trace ("Movendo de " ++ show (x1, y1) ++ " para " ++ show (nx, ny) ++
                  " com velocidade: " ++ show vel) (nx, ny)
  where
    dx = x2 - x1
    dy = y2 - y1
    distancia = sqrt (dx^2 + dy^2)


atualizaTorres :: [Torre] -> [Inimigo] -> ([Torre], [Inimigo])
atualizaTorres [] inimigos = ([], inimigos)
atualizaTorres (torre:restoTorres) inimigos =
    let 
        -- Identifica os inimigos no alcance da torre
        inimigosAlvo = inimigosNoAlcance torre inimigos
        _ = trace ("Torre " ++ show torre ++ " com inimigos no alcance: " ++ show inimigosAlvo) ()

        -- Aplica o dano apenas se a torre estiver pronta para disparar
        inimigosAtualizados
            | tempoTorre torre == 0 && not (null inimigosAlvo) =
                let atualizados = map (\i -> 
                        if i `elem` inimigosAlvo
                        then trace ("Torre " ++ show torre ++ " atingindo inimigo: " ++ show i) $
                             atingeInimigo torre i
                        else i) inimigos
                in trace ("Inimigos atualizados após disparo: " ++ show atualizados) atualizados
            | otherwise = inimigos
        _ = trace ("Inimigos após atualização: " ++ show inimigosAtualizados) ()

        -- Atualiza o tempo da torre
        torreAtualizada
            | tempoTorre torre > 0 = 
                let novaTorre = torre { tempoTorre = tempoTorre torre - 1 }
                in trace ("Torre " ++ show torre ++ " em cooldown: tempo restante " ++ show (tempoTorre novaTorre)) novaTorre
            | tempoTorre torre == 0 && not (null inimigosAlvo) =
                let novaTorre = torre { tempoTorre = cicloTorre torre }
                in trace ("Torre " ++ show torre ++ " reiniciou ciclo com tempo " ++ show (cicloTorre torre)) novaTorre
            | otherwise = 
                trace ("Torre " ++ show torre ++ " sem ação neste tick") torre

        -- Atualiza as outras torres recursivamente
        (outrasTorres, inimigosFinal) = atualizaTorres restoTorres inimigosAtualizados
        _ = trace ("Inimigos finais após atualização de todas as torres: " ++ show inimigosFinal) ()
    in 
        (torreAtualizada : outrasTorres, inimigosFinal)


atualizaInimigo :: Torre -> Inimigo -> Inimigo
atualizaInimigo torre inimigo =
    let danoAplicado = danoTorre torre
        vidaRestante = max 0 (vidaInimigo inimigo - danoAplicado)
    in inimigo { vidaInimigo = vidaRestante }

atualizaInimigos :: Tempo -> Jogo -> Jogo
atualizaInimigos _ jogo@Jogo { inimigosJogo, baseJogo } =
    let 
        basePos = posicaoBase baseJogo
        -- Processa inimigos para determinar os restantes e o dano à base
        (inimigosRestantes, danoBase, creditosGanhos) = processaInimigos inimigosJogo basePos

        -- Atualiza apenas a vida da base com o dano recebido
        novaBase = baseJogo 
            { vidaBase = max 0 (vidaBase baseJogo - fromIntegral danoBase)
            , creditosBase = creditosBase baseJogo + creditosGanhos }
        
        -- Atualiza o estado do jogo com a nova base
        novoJogo = jogo { baseJogo = novaBase }
        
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
ajustaVelocidade :: [Projetil] -> Float -> Float 
ajustaVelocidade [] velocidade = velocidade 
ajustaVelocidade (p:ps) velocidade = case tipoProjetil p of 
    Gelo   -> 0 -- gelo impede movimento 
    Resina -> max 0 (velocidade - 0.3) -- reduz velocidade
    _      -> ajustaVelocidade ps velocidade 


aplicaDanoContinuo :: [Projetil] -> Float -> Tempo -> Float
aplicaDanoContinuo [] vida _ = vida
aplicaDanoContinuo (p:ps) vida tempo =
    let dano = case tipoProjetil p of
                 Fogo   -> tempo * 1
                 Gelo   -> 0.0
                 Resina -> 0.0
        novaVida = vida - dano
        projeteisRestantes = case duracaoProjetil p of
                               Finita d | d <= tempo -> ps -- Remove projétil expirado
                               Finita d -> p { duracaoProjetil = Finita (d - tempo) } : ps
                               Infinita  -> p : ps
    in aplicaDanoContinuo projeteisRestantes novaVida tempo


-- | Calcula a nova posição do inimigo baseado na direção e na distância 
calculaNovaPosicao :: Posicao -> Direcao -> Float -> Posicao
calculaNovaPosicao (x, y) direcao deslocamento = case direcao of 
    Norte -> (x, y + deslocamento)
    Sul -> (x, y - deslocamento)
    Este -> (x + deslocamento, y)
    Oeste -> (x - deslocamento, y)

processaInimigos :: [Inimigo] -> Posicao -> ([Inimigo], Int,Int)
processaInimigos [] _ = ([], 0,0)
processaInimigos (i:is) basePos
    | atingiuBase i basePos =
        let (restantes, dano,butim) = processaInimigos is basePos
        in trace ("Inimigo atingiu a base: " ++ show i) $
           (restantes, dano + round (ataqueInimigo i), butim)
    | foiEliminado i basePos =
        let (restantes, dano, butim) = processaInimigos is basePos
        in trace ("Inimigo eliminado por torre: " ++ show i) $
           (restantes, dano, butim + butimInimigo i)
    | otherwise =
        let projeteisAtualizados = mapMaybe processaProjetil (projeteisInimigo i)
            vidaAtualizada = aplicaDanoContinuo projeteisAtualizados (vidaInimigo i) 1
            inimigoAtualizado = i { projeteisInimigo = projeteisAtualizados, vidaInimigo = max 0 vidaAtualizada }
            (restantes, dano, butim) = processaInimigos is basePos
        in trace ("Inimigo ativo: " ++ show inimigoAtualizado) $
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


processaProjetil :: Projetil -> Maybe Projetil
processaProjetil projetil =
    case duracaoProjetil projetil of
        Finita d | d <= 0 -> Nothing
        Finita d -> Just projetil { duracaoProjetil = Finita (d - 1) }
        Infinita -> Just projetil



