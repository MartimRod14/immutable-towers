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
atualizaJogo _ jogo = jogo
atualizaJogo tempo jogo =
    let 
        -- Atualiza o comportamento das torres e inimigos
        (torresAtualizadas, inimigosAtualizados) = atualizaTorres (torresJogo jogo) (inimigosJogo jogo)
    in 
        jogo {torresJogo = torresAtualizadas, inimigosJogo = inimigosAtualizados}
    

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


