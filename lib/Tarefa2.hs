{-|
Module      : Tarefa2
Description : Auxiliares do Jogo
Copyright   : Pedro Miguel de Abreu Argainha <a104351@alunos.uminho.pt>
              Martim Amaral Silva Monteiro Rodrigues <a107320@alunos.uminho.pt>


Módulo para a realização da Tarefa 2 de LI1 em 2024/25.
-}
module Tarefa2 where

import LI12425

-- Função que calcula a distância entre dois pontos
distancia :: Posicao -> Posicao -> Float
distancia (x1, y1) (x2, y2) = sqrt ((x2 - x1)^2 + (y2 - y1)^2)


-- | Identifica os inimigos que estão no alcance de uma torre
inimigosNoAlcance :: Torre -> [Inimigo] -> [Inimigo]
inimigosNoAlcance = 

-- Função para obter os inimigos no alcance da torre
inimigosNoAlcance :: Torre -> [Inimigo] -> [Inimigo]
inimigosNoAlcance torre inimigos =
    [ inimigo | inimigo <- inimigos, distancia (posicaoTorre torre) (posicaoInimigo inimigo) <= alcanceTorre torre ]


inimigosNoAlcance :: Torre -> [Inimigo] -> [Inimigo]
inimigosNoAlcance torre inimigos = verificaAlcance inimigos
  where
    verificaAlcance [] = []  -- Caso base: lista vazia, retorna vazia
    verificaAlcance (inimigo:resto)l
      | distancia (posicaoTorre torre) (posicaoInimigo inimigo) <= alcanceTorre torre =
          inimigo : verificaAlcance resto  -- Inimigo no alcance, adiciona à lista
      | otherwise = verificaAlcance resto  -- Fora do alcance, ignora


-- | Aplica o impacto de um projétil num inimigo
atingeInimigo :: Torre -> Inimigo -> Inimigo
atingeInimigo = undefined

-- | Ativa um efeito num inimigo ao ser atingido
ativaInimigo :: Portal -> [Inimigo] -> (Portal, [Inimigo])
ativaInimigo = undefined

-- | Verifica se o jogo terminou (o jogador ganhou ou perdeu)
terminouJogo :: Jogo -> Bool
terminouJogo = undefined

-- | Verifica se o jogador ganhou o jogo
ganhouJogo :: Jogo -> Bool
ganhouJogo = undefined

-- | Verifica se o jogador perdeu o jogo
perdeuJogo :: Jogo -> Bool
perdeuJogo = undefined
