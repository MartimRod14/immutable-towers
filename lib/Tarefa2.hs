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
distancia :: (Floating a) => (a, a) -> (a, a) -> a
distancia (x1, y1) (x2, y2) = sqrt (((x2 - x1) ** 2) + ((y2 - y1) ** 2))


-- | Identifica os inimigos que estão no alcance de uma torreinimigosNoAlcance :: Torre -> [Inimigo] -> [Inimigo]

inimigosNoAlcance :: Torre -> [Inimigo] -> [Inimigo]
inimigosNoAlcance torre inimigos = verificaAlcance inimigos
  where
    -- Coordenadas da torre
    (tx, ty) = posicaoTorre torre

    -- Limites do alcance quadrado da torre
    alcance = alcanceTorre torre
    minX = tx - alcance
    maxX = tx + alcance
    minY = ty - alcance
    maxY = ty + alcance

    -- Verifica se um inimigo está dentro do alcance quadrado
    estaNoAlcance :: Inimigo -> Bool
    estaNoAlcance inimigo =
      let (ix, iy) = posicaoInimigo inimigo
      in ix >= minX && ix <= maxX && iy >= minY && iy <= maxY

    -- Função recursiva para verificar a lista de inimigos
    verificaAlcance [] = []
    verificaAlcance (inimigo:resto)
      | estaNoAlcance inimigo = inimigo : verificaAlcance resto
      | otherwise = verificaAlcance resto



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
atingeInimigo torre inimigo@Inimigo { vidaInimigo, projeteisInimigo } =
    let
        -- Calcula o novo valor da vida do inimigo
        novaVida = max 0 (vidaInimigo - danoTorre torre)
        -- Adiciona os efeitos do projétil da torre
        novosProjeteis = atualizaSinergia (projetilTorre torre) projeteisInimigo
    in
        inimigo { vidaInimigo = novaVida, projeteisInimigo = novosProjeteis }


novaVida :: Float -> Float -> Float
novaVida vidaAtual dano = max 0 (vidaAtual - dano)



-- Remove todos os projéteis de um tipo específico da lista de projéteis (projeteisInimigo).

removeTipo :: TipoProjetil -> [Projetil] -> [Projetil]
removeTipo _ [] = []
removeTipo tipo (proj:resto) =
  if tipoProjetil proj == tipo
    then removeTipo tipo resto
    else proj : removeTipo tipo resto



-- Verifica se existe pelo menos um projétil de um tipo específico na lista.

existe :: TipoProjetil -> [Projetil] -> Bool
existe _ [] = False
existe tipo (proj:resto) =
  if tipoProjetil proj == tipo
    then True
    else existe tipo resto

-- Dobra a duração do primeiro projétil de um tipo específico encontrado na lista.

dobraDuracao :: TipoProjetil -> [Projetil] -> [Projetil]
dobraDuracao _ [] = []
dobraDuracao tipo (proj:resto) =
  if tipoProjetil proj == tipo
    then proj { duracaoProjetil = case duracaoProjetil proj of
                                    Finita d -> Finita (2 * d)
                                    _        -> duracaoProjetil proj } : resto
    else proj : dobraDuracao tipo resto



combinaDuracaoProjetil :: TipoProjetil -> [Projetil] -> [Projetil]
combinaDuracaoProjetil tipo projeteis =
  let (mesmoTipo, outros) = separaTipo tipo projeteis
      duracaoTotal = foldr somaDuracao (Finita 0) (map duracaoProjetil mesmoTipo)
  in if null mesmoTipo
        then outros -- Não há projéteis do mesmo tipo
        else Projetil tipo duracaoTotal : outros -- Combina em um único projétil


-- Função auxiliar para somar durações
somaDuracao :: Duracao -> Duracao -> Duracao
somaDuracao (Finita t1) (Finita t2) = Finita (t1 + t2)
somaDuracao Infinita _              = Infinita
somaDuracao _ Infinita              = Infinita


-- Função auxiliar para separar projéteis de um tipo específico
separaTipo :: TipoProjetil -> [Projetil] -> ([Projetil], [Projetil])
separaTipo _ [] = ([], [])
separaTipo tipo (proj:resto)
  | tipoProjetil proj == tipo = let (iguais, diferentes) = separaTipo tipo resto
                                in (proj:iguais, diferentes)
  | otherwise = let (iguais, diferentes) = separaTipo tipo resto
                in (iguais, proj:diferentes)

atualizaSinergia :: Projetil -> [Projetil] -> [Projetil]
atualizaSinergia projTorre projAtivos
    | existe Fogo projAtivos && existe Gelo projAtivos =
        removeTipo Fogo (removeTipo Gelo projAtivos) -- Fogo e Gelo cancelam
    | existe Fogo projAtivos && existe Resina projAtivos =
        dobraDuracao Fogo (removeTipo Resina projAtivos) -- Fogo e Resina dobram duração do Fogo
    | otherwise =
        let tipo = tipoProjetil projTorre
        in if existe tipo projAtivos
           then projAtivos -- Não adiciona projétil duplicado
           else projTorre : projAtivos -- Adiciona projétil se ainda não está presente



-- | Ativa o próximo inimigo a ser lançado por um portal
ativaInimigo :: Portal -> [Inimigo] -> (Portal, [Inimigo])
ativaInimigo portal inimigosAtivos = 
  let ondas = ondasPortal portal 
  in if null ondas 
       then (portal, inimigosAtivos) -- se não há ondas, retorna o portal como está
       else 
        let primeiraOnda = head ondas 
            restoOndas = tail ondas 
            inimigosDaOnda = inimigosOnda primeiraOnda 
        in if null inimigosDaOnda
              then -- Se a primeira onda está vazia, removemos a onda
                let novoPortal = portal { ondasPortal = restoOndas }
                in (novoPortal, inimigosAtivos)
              else -- Caso contrário, movemos o primeiro inimigo
                let inimigoParaMover = head inimigosDaOnda
                    restoInimigosDaOnda = tail inimigosDaOnda
                    novaOnda = primeiraOnda { inimigosOnda = restoInimigosDaOnda }
                    novoPortal = portal { ondasPortal = novaOnda : restoOndas }
                    novosInimigosAtivos = inimigoParaMover : inimigosAtivos
                in (novoPortal, novosInimigosAtivos)

-- | Verifica se o jogo terminou (o jogador ganhou ou perdeu)
terminouJogo :: Jogo -> Bool
terminouJogo jogo = ganhouJogo jogo || perdeuJogo jogo

-- | Verifica se o jogador ganhou o jogo
ganhouJogo :: Jogo -> Bool
ganhouJogo jogo = 
  null (inimigosJogo jogo) && -- sem inimigos ativos 
  all (null . inimigosOnda) (concatMap ondasPortal (portaisJogo jogo)) && -- sem inimigos por lançar
  vidaBase (baseJogo jogo) > 0 -- vida de base positiva

-- | Verifica se o jogador perdeu o jogo
perdeuJogo :: Jogo -> Bool
perdeuJogo jogo = vidaBase (baseJogo jogo) <= 0 -- base sem vida
