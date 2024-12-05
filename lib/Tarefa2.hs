{-|
Module      : Tarefa2
Description : Auxiliares do Jogo
Copyright   : Pedro Miguel de Abreu Argainha <a104351@alunos.uminho.pt>
              Martim Amaral Silva Monteiro Rodrigues <a107320@alunos.uminho.pt>


Módulo para a realização da Tarefa 2 de LI1 em 2024/25.
-}
module Tarefa2 where

import LI12425

-- Função auxiliar utilizada para calcular a distância entre dois pontos
distancia :: Posicao -> Posicao -> Float
distancia (x1, y1) (x2, y2) = sqrt ((x2 - x1)^2 + (y2 - y1)^2)

-- | Identifica os inimigos que estão no alcance de uma torre
inimigosNoAlcance :: Torre -> [Inimigo] -> [Inimigo]
inimigosNoAlcance torre inimigos = verificaAlcance inimigos
  where
    verificaAlcance [] = []  -- Caso base: lista vazia, retorna vazia
    verificaAlcance (inimigo:resto)
      | distancia (posicaoTorre torre) (posicaoInimigo inimigo) <= alcanceTorre torre =
          inimigo : verificaAlcance resto  -- Inimigo no alcance, adiciona à lista
      | otherwise = verificaAlcance resto  -- Fora do alcance, ignora


  -- exemplos de teste verifica alcance
  -- verificaAlcance (Torre (0.0, 0.0) 5.0)   [ Inimigo (3.0, 3.0), Inimigo (3.0, 6.0), Inimigo (5.0, 5.0) ]




-- Entrada

-- torre contém informações do 
          -- dano  
          -- tipo de projétil

-- inimigo contém informações de 
          -- Posicao
          -- vida
          -- lista de Projetil ativos


-- Função principal para atualizar o estado do inimigo ao ser atingido por uma torre}

atingeInimigo :: Torre -> Inimigo -> Inimigo
atingeInimigo torre inimigo = undefined



existe :: TipoProjetil -> Projetil -> Bool
existe _ [] = False
existe tipo (proj:resto) =
  if tipoProjetil proj == tipo
    then True
    else existe tipo resto


removeTipo :: TipoProjetil -> Projetil -> Projetil
removeTipo _ [] = []
removeTipo tipo (proj:resto) =
  if tipoProjetil proj /= tipo
    then proj : removeTipo tipo resto
    else removeTipo tipo resto


dobraDuracao :: TipoProjetil -> Projetil -> Projetil
dobraDuracao _ [] = []
dobraDuracao tipo (proj:resto) =
  if tipoProjetil proj == tipo
    then proj { duracaoProjetil = 2 * duracaoProjetil proj } : dobraDuracao tipo resto
    else proj : dobraDuracao tipo resto



combinaProjetil :: Projetil -> Projetil -> Projetil
combinaProjetil novoProj [] = [novoProj]
combinaProjetil novoProj (proj:resto) =
  if tipoProjetil proj == tipoProjetil novoProj
    then combinaProjetil (novoProj { duracaoProjetil = duracaoProjetil novoProj + duracaoProjetil proj }) resto
    else proj : combinaProjetil novoProj resto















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
