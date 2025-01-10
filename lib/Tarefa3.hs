{-|
Module      : Tarefa3
Description : Mecânica do Jogo
Copyright   : Pedro Miguel de Abreu Argainha <a104351@alunos.uminho.pt>
              Martim Amaral Silva Monteiro Rodrigues <a107320@alunos.uminho.pt


Módulo para a realização da Tarefa 3 de LI1 em 2024/25.
-}
module Tarefa3 where

import LI12425
import Tarefa2 
import Data.Maybe
import Debug.Trace

-- | Atualiza o estado do jogo com base no tempo decorrido.
import Debug.Trace (trace)

atualizaJogo :: Tempo -> Jogo -> Jogo
atualizaJogo tempo jogo
    | tempo == 0 = jogo -- Não faz alterações se o tempo for 0
    | otherwise =
        let 
            -- Atualiza torres e inimigos
            (torresAtualizadas, inimigosAtualizados) = 
                atualizaTorres (torresJogo jogo) (inimigosJogo jogo)
            
            -- Atualiza portais e novos inimigos
            (portaisAtualizados, novosInimigos) = 
                atualizaPortais tempo (portaisJogo jogo) inimigosAtualizados
            
            -- Atualiza movimentos e efeitos dos inimigos
            jogoComInimigosAtualizados = 
                atualizaInimigos tempo jogo { inimigosJogo = novosInimigos }
        in 
            jogoComInimigosAtualizados 
                { torresJogo = torresAtualizadas
                , portaisJogo = portaisAtualizados
                }


atualizaTorres :: [Torre] -> [Inimigo] -> ([Torre], [Inimigo])
atualizaTorres [] inimigos = ([], inimigos)
atualizaTorres (torre:restoTorres) inimigos =
    let 
        -- Identifica os inimigos no alcance da torre
        inimigosAlvo = inimigosNoAlcance torre inimigos

        -- Aplica o dano diretamente aos inimigos no alcance
        inimigosAtualizados = map (\i -> if i `elem` inimigosAlvo
                                         then atingeInimigo torre i
                                         else i) inimigos

        -- Atualiza o tempo da torre
        torreAtualizada
            | tempoTorre torre > 0 = torre { tempoTorre = tempoTorre torre - 1 }
            | not (null inimigosAlvo) = torre { tempoTorre = cicloTorre torre }
            | otherwise = torre 
        (outrasTorres, inimigosFinal) = atualizaTorres restoTorres inimigosAtualizados
    in (torreAtualizada : outrasTorres, inimigosFinal)

atualizaInimigo :: Torre -> Inimigo -> Inimigo
atualizaInimigo torre inimigo =
    let danoAplicado = danoTorre torre
        vidaRestante = max 0 (vidaInimigo inimigo - danoAplicado)
    in inimigo { vidaInimigo = vidaRestante }


atualizaInimigos :: Tempo -> Jogo -> Jogo
atualizaInimigos tempo jogo@Jogo { inimigosJogo, baseJogo } =
    let 
        basePos = posicaoBase baseJogo
        -- Atualiza movimento e projéteis dos inimigos
        inimigosAtualizados = map (aplicaMovimentoInimigo tempo) inimigosJogo
        -- Processa os inimigos para determinar os restantes, butim ganho e dano à base
        (inimigosRestantes, butimGanho, danoBase) = processaInimigos inimigosAtualizados basePos
        -- Atualiza a base com o dano recebido e o butim ganho
        novaBase = baseJogo 
            { vidaBase = max 0 (vidaBase baseJogo - fromIntegral danoBase)
            , creditosBase = creditosBase baseJogo + butimGanho }
    in 
        jogo { inimigosJogo = inimigosRestantes, baseJogo = novaBase }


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
                 Fogo   -> tempo * 0.5
                 Gelo   -> 0.0
                 Resina -> 0.0
    in aplicaDanoContinuo ps (vida - dano) tempo



-- | Calcula a nova posição do inimigo baseado na direção e na distância 
calculaNovaPosicao :: Posicao -> Direcao -> Float -> Posicao
calculaNovaPosicao (x, y) direcao deslocamento = case direcao of 
    Norte -> (x, y + deslocamento)
    Sul -> (x, y - deslocamento)
    Este -> (x + deslocamento, y)
    Oeste -> (x - deslocamento, y)

processaInimigos :: [Inimigo] -> Posicao -> ([Inimigo], Int, Int)
processaInimigos [] _ = ([], 0, 0)
processaInimigos (i:is) basePos
    | atingiuBase i basePos =
        -- Inimigo atingiu a base, soma o dano e o remove
        let (restantes, butim, dano) = processaInimigos is basePos
        in (restantes, butim, dano + round (ataqueInimigo i))
    | foiEliminado i =
        -- Inimigo foi eliminado, soma o butim e o remove
        let (restantes, butim, dano) = processaInimigos is basePos
        in (restantes, butim + butimInimigo i, dano)
    | otherwise =
        -- Inimigo continua ativo, atualiza sua vida e projéteis
        let projeteisAtualizados = mapMaybe processaProjetil (projeteisInimigo i)
            vidaAtualizada = aplicaDanoContinuo projeteisAtualizados (vidaInimigo i) 1
            inimigoAtualizado = i { projeteisInimigo = projeteisAtualizados, vidaInimigo = max 0 vidaAtualizada }
            (restantes, butim, dano) = processaInimigos is basePos
        in (inimigoAtualizado : restantes, butim, dano)



atingiuBase :: Inimigo -> Posicao -> Bool
atingiuBase Inimigo {posicaoInimigo = (ix, iy)} (bx, by) =
    sqrt ((bx - ix) ** 2 + (by - iy) ** 2) <= 1 -- Verifica se está muito próximo


-- | Verifica se o inimigo foi eliminado 
foiEliminado :: Inimigo -> Bool 
foiEliminado Inimigo { vidaInimigo } = vidaInimigo <= 0 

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

ajustaVida :: Inimigo -> Inimigo
ajustaVida inimigo =
    inimigo { vidaInimigo = max 0 (vidaInimigo inimigo - danoRecebido) }
  where
    danoRecebido = sum (map calculaDano (projeteisInimigo inimigo))

-- Exemplo de cálculo de dano com base no tipo de projétil.
calculaDano :: Projetil -> Float
calculaDano projetil =
    case tipoProjetil projetil of
        Fogo   -> 30.0
        Gelo   -> 20.0
        Resina -> 15.0

ajustaTempo :: Torre -> Torre
ajustaTempo torre =
    torre { tempoTorre = max 0 (tempoTorre torre - 1) }

processaProjetil :: Projetil -> Maybe Projetil
processaProjetil projetil =
    case duracaoProjetil projetil of
        Finita d -> if d - 1 <= 0 then Nothing else Just projetil { duracaoProjetil = Finita (d - 1) }
        Infinita -> Just projetil

