
{-|
Module      : Tarefa2
Description : Auxiliares do Jogo
Copyright   : Pedro Miguel de Abreu Argainha <a104351@alunos.uminho.pt>
              Martim Amaral Silva Monteiro Rodrigues <a107320@alunos.uminho.pt>
Módulo para a realização da Tarefa 2 de LI1 em 2024/25.
-}
module Tarefa2 where
import LI12425

-- | Função auxiliar utilizada para calcular a distância entre dois pontos
distancia :: (Floating a) => (a, a) -> (a, a) -> a
distancia (x1, y1) (x2, y2) = sqrt ((x2 - x1) ** 2 + (y2 - y1) ** 2)

-- | Identifica os inimigos que estão no alcance de uma torre
inimigosNoAlcance :: Torre -> [Inimigo] -> [Inimigo]
inimigosNoAlcance torre = verificaAlcance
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
-- Função principal para atualizar o estado do inimigo ao ser atingido por uma torre
-- Verifica se o inimigo ainda está vivo antes de aplicar o dano

-- | Aplica dano a um inimigo baseado na torre
atingeInimigo :: Torre -> Inimigo -> Inimigo
atingeInimigo torre inimigo =
    let danoAplicado = danoTorre torre -- Sempre aplica o dano da torre
        vidaRestante = max 0 (vidaInimigo inimigo - danoAplicado)
        projeteisAtualizados = atualizaSinergia (projetilTorre torre) (projeteisInimigo inimigo)
    in inimigo { vidaInimigo = vidaRestante, projeteisInimigo = projeteisAtualizados }


-- | Calcula a nova vida
novaVida :: Float -> Float -> Float
novaVida vidaAtual dano = vidaAtual - dano

-- | Remove todos os projéteis de um tipo específico da lista de projéteis (projeteisInimigo).
removeTipo :: TipoProjetil -> [Projetil] -> [Projetil]
removeTipo _ [] = []
removeTipo tipo (proj:resto) =
  if tipoProjetil proj == tipo
    then removeTipo tipo resto
    else proj : removeTipo tipo resto

-- | Verifica se existe pelo menos um projétil de um tipo específico na lista.
existe :: TipoProjetil -> [Projetil] -> Bool
existe _ [] = False
existe tipo (proj:resto) =
  (tipoProjetil proj == tipo) || existe tipo resto

-- | Dobra a duração do primeiro projétil de um tipo específico encontrado na lista.
dobraDuracao :: TipoProjetil -> [Projetil] -> [Projetil]
dobraDuracao _ [] = []
dobraDuracao tipo (proj:resto) =
  if tipoProjetil proj == tipo
    then proj { duracaoProjetil = case duracaoProjetil proj of
                                    Finita d -> Finita (2 * d)
                                    _        -> duracaoProjetil proj } : resto
    else proj : dobraDuracao tipo resto


-- | Combina a duração de projéteis do mesmo tipo.
-- Se houver projéteis do tipo especificado, suas durações são somadas
-- e combinadas em um único projétil. Os outros projéteis permanecem
-- inalterados na lista.
-- 
-- ==== Exemplos
--
-- >>> combinaDuracaoProjetil Fogo [Projetil Fogo (Finita 3), Projetil Fogo (Finita 2), Projetil Gelo (Finita 5)]
-- [Projetil Fogo (Finita 5), Projetil Gelo (Finita 5)]
--
-- >>> combinaDuracaoProjetil Gelo [Projetil Fogo (Finita 3), Projetil Gelo (Finita 4)]
-- [Projetil Gelo (Finita 4), Projetil Fogo (Finita 3)]
--
-- >>> combinaDuracaoProjetil Resina [Projetil Fogo (Finita 3)]
-- [Projetil Fogo (Finita 3)]
combinaDuracaoProjetil :: TipoProjetil -> [Projetil] -> [Projetil]
combinaDuracaoProjetil tipo projeteis =
  let (mesmoTipo, outros) = separaTipo tipo projeteis
      duracaoTotal = foldr (somaDuracao . duracaoProjetil) (Finita 0) mesmoTipo
  in if null mesmoTipo
        then outros -- Não há projéteis do mesmo tipo
        else Projetil tipo duracaoTotal : outros -- Combina em um único projétil

-- | Atualiza a lista de projéteis de acordo com as regras de sinergia.
-- Aplica as seguintes regras, em ordem de precedência:
-- 
-- 1. Remove Fogo e Gelo caso ambos estejam presentes.
-- 2. Remove Resina e dobra a duração de Fogo caso ambos estejam presentes.
-- 3. Combina a duração de projéteis do mesmo tipo.
-- 4. Adiciona o projétil da torre caso ele ainda não exista na lista.
--
-- ==== Exemplos
--
-- Regra i: Remove Fogo e Gelo
-- >>> atualizaSinergia (Projetil Fogo (Finita 5)) [Projetil Fogo (Finita 3), Projetil Gelo (Finita 5)]
-- []
--
-- Regra ii: Remove Resina e dobra Fogo
-- >>> atualizaSinergia (Projetil Fogo (Finita 5)) [Projetil Fogo (Finita 3), Projetil Resina (Finita 5)]
-- [Projetil Fogo (Finita 10)]
--
-- Regra iii: Combina duração
-- >>> atualizaSinergia (Projetil Fogo (Finita 5)) [Projetil Fogo (Finita 3), Projetil Fogo (Finita 2)]
-- [Projetil Fogo (Finita 5)]
--
-- Regra iv: Adiciona novo projétil
-- >>> atualizaSinergia (Projetil Gelo (Finita 4)) [Projetil Fogo (Finita 3)]
-- [Projetil Gelo (Finita 4), Projetil Fogo (Finita 3)]
atualizaSinergia :: Projetil -> [Projetil] -> [Projetil]
atualizaSinergia projTorre projAtivos
  | existe Fogo projAtivos && existe Gelo projAtivos =
      removeTipo Fogo (removeTipo Gelo projAtivos) -- Regra i
  | existe Fogo projAtivos && existe Resina projAtivos =
      dobraDuracao Fogo (removeTipo Resina projAtivos) -- Regra ii
  | otherwise =
      let tipo = tipoProjetil projTorre
          novosProjeteis = combinaDuracaoProjetil tipo projAtivos
      in if existe tipo projAtivos
            then novosProjeteis -- Se já existe, não adiciona duplicado
            else projTorre : novosProjeteis -- Adiciona o novo projétil se não existe



-- | Função auxiliar para somar durações
somaDuracao :: Duracao -> Duracao -> Duracao
somaDuracao (Finita t1) (Finita t2) = Finita (t1 + t2)
somaDuracao Infinita _              = Infinita
somaDuracao _ Infinita              = Infinita

-- | Função auxiliar para separar projéteis de um tipo específico
separaTipo :: TipoProjetil -> [Projetil] -> ([Projetil], [Projetil])
separaTipo _ [] = ([], [])
separaTipo tipo (proj:resto)
  | tipoProjetil proj == tipo = let (iguais, diferentes) = separaTipo tipo resto
                                in (proj:iguais, diferentes)
  | otherwise = let (iguais, diferentes) = separaTipo tipo resto
                in (iguais, proj:diferentes)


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
  null (inimigosJogo jogo) && -- sem inimigos ativos  -- sem inimigos ativos  -- sem inimigos ativos  -- sem inimigos ativos 
   -- sem inimigos ativos 
  all (all (null . inimigosOnda) . ondasPortal) (portaisJogo jogo) && -- sem inimigos por lançar -- sem inimigos por lançar -- sem inimigos por lançar -- sem inimigos por lançar
   -- sem inimigos por lançar
  vidaBase (baseJogo jogo) > 0 -- vida de base positiva

-- | Verifica se o jogador perdeu o jogo
perdeuJogo :: Jogo -> Bool
perdeuJogo jogo = vidaBase (baseJogo jogo) <= 0 -- base sem vida