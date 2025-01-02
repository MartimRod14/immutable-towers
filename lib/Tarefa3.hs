{-|
Module      : Tarefa3
Description : Mecânica do Jogo
Copyright   : Pedro Miguel de Abreu Argainha <a104351@alunos.uminho.pt>
              Martim Amaral Silva Monteiro Rodrigues <a107320@alunos.uminho.pt>


Módulo para a realização da Tarefa 3 de LI1 em 2024/25.
-}
module Tarefa3 where

import LI12425
import Tarefa2 

-- | Atualiza o estado do jogo com base no tempo decorrido.
atualizaJogo :: Tempo -> Jogo -> Jogo
atualizaJogo tempo jogo =
    let 
        -- Atualiza o comportamento das torres e inimigos
        (torresAtualizadas, inimigosAtualizados) = atualizaTorres (torresJogo jogo) (inimigosJogo jogo)
        -- Atualiza os portais e inimigos lançados
        (portaisAtualizados, novosInimigos) = atualizaPortais tempo (portaisJogo jogo) inimigosAtualizados
        -- Atualiza o estado dos inimigos
        jogoComInimigosAtualizados = atualizaInimigos tempo jogo { inimigosJogo = novosInimigos }
    in 
        jogoComInimigosAtualizados 
            { torresJogo = torresAtualizadas
            , portaisJogo = portaisAtualizados
            }



-- | Atualiza o comportamento das torres no jogo

atualizaTorres :: [Torre] ->  [Inimigo] -> ([Torre], [Inimigo])
atualizaTorres [] inimigos = ([], inimigos)
atualizaTorres (torre:restoTorres) inimigos =
    let 
        -- Inimigos no alcance da torre
        inimigosAlvo = inimigosNoAlcance torre inimigos 

        -- Determina os inimigos que serão atingidos (limite pela rajada)
        inimigosAtingidos =  take (rajadaTorre torre) inimigosAlvo

        -- Atualiza os inimigos atingidos (reduz a vida e aplica sinergias)
        inimigosAtualizados = foldr (atualizaInimigo torre) inimigos inimigosAtingidos

        -- Atualiza o tempo da torre
        torreAtualizada
            | tempoTorre torre > 0 = torre { tempoTorre = tempoTorre torre - 1}
            | null inimigosAtingidos = torre -- Torre pronta, mas sem inimigos para atingir
            | otherwise = torre { tempoTorre = cicloTorre torre} -- Torre dispara e reinicia o ciclo
    in 
        let (outrasTorres, inimigosFinal) = atualizaTorres restoTorres inimigosAtualizados
        in (torreAtualizada : outrasTorres, inimigosFinal)

-- | Atualiza um inimigo quando atingido por uma torre 
atualizaInimigo :: Torre -> Inimigo -> [Inimigo] -> [Inimigo]
atualizaInimigo torre inimigo inimigos =
    map (\i -> if i == inimigo then atingeInimigo torre i else i) inimigos

-- | Atualiza o estado dos inimigos ativos e da base 
atualizaInimigos :: Tempo -> Jogo -> Jogo
atualizaInimigos tempo jogo@Jogo { inimigosJogo, baseJogo } =
    let inimigosAtualizados = map (aplicaMovimentoInimigo tempo) inimigosJogo
        (inimigosRestantes, butimGanho, danoBase) = processaInimigos inimigosAtualizados
        novaBase = baseJogo { vidaBase = vidaBase baseJogo - fromIntegral danoBase
                            , creditosBase = creditosBase baseJogo + butimGanho }
    in jogo { inimigosJogo = inimigosRestantes, baseJogo = novaBase }

-- | Atualiza a posição de um inimigo aplicando efeitos ativos 
aplicaMovimentoInimigo :: Tempo -> Inimigo -> Inimigo 
aplicaMovimentoInimigo tempo inimigo@Inimigo {posicaoInimigo, direcaoInimigo, velocidadeInimigo, projeteisInimigo } = 
  let velocidade = ajustaVelocidade projeteisInimigo velocidadeInimigo
      novaPosicao = calculaNovaPosicao posicaoInimigo direcaoInimigo (tempo * velocidade)
      novaVidaAtualizada = aplicaDanoContinuo projeteisInimigo (vidaInimigo inimigo) tempo 
  in inimigo { posicaoInimigo = novaPosicao, vidaInimigo = novaVidaAtualizada }

-- | Ajusta a velocidade do inimigo considerando os efeitos ativos
ajustaVelocidade :: [Projetil] -> Float -> Float 
ajustaVelocidade [] velocidade = velocidade 
ajustaVelocidade (p:ps) velocidade = case tipoProjetil p of 
    Gelo   -> 0 -- gelo impede movimento 
    Resina -> max 0 (velocidade - 0.3) -- reduz velocidade
    _      -> ajustaVelocidade ps velocidade 

-- | Aplica dano contínuo por efeito de projéteis 
aplicaDanoContinuo :: [Projetil] -> Float -> Tempo -> Float
aplicaDanoContinuo [] vida _ = vida
aplicaDanoContinuo (p:ps) vida tempo = case tipoProjetil p of
    Fogo -> aplicaDanoContinuo ps (vida - tempo * 1.0) tempo -- 1 dano por segundo 
    _    -> aplicaDanoContinuo ps vida tempo

-- | Calcula a nova posição do inimigo baseado na direção e na distância 
calculaNovaPosicao :: Posicao -> Direcao -> Float -> Posicao
calculaNovaPosicao (x, y) direcao deslocamento = case direcao of 
    Norte -> (x, y + deslocamento)
    Sul -> (x, y - deslocamento)
    Este -> (x + deslocamento, y)
    Oeste -> (x - deslocamento, y)

-- | Processa os inimigos para determinar quais continuam no jogo 
processaInimigos :: [Inimigo] -> ([Inimigo], Int, Int)
processaInimigos [] = ([], 0, 0)
processaInimigos (i:is)
    | atingiuBase i = let (restantes, butim, dano) = processaInimigos is 
                      in (restantes, butim, dano + round (ataqueInimigo i))
    | foiEliminado i = let (restantes, butim, dano) = processaInimigos is 
                       in (restantes, butim + butimInimigo i, dano)
    | otherwise = let (restantes, butim, dano) = processaInimigos is
                  in (i:restantes, butim, dano)

-- | Verifica se o inimigo atingiu a base 
atingiuBase :: Inimigo -> Bool 
atingiuBase Inimigo {posicaoInimigo = (x,y)} = x <= 0 || y <= 0 -- Exemplo de lógica, ajustar conforme necessário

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

