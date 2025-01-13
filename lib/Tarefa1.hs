{-|
Module      : Tarefa1
Description : Invariantes do Jogo
Copyright   : Pedro Miguel de Abreu Argainha <a104351@alunos.uminho.pt>
              Martim Amaral Silva Monteiro Rodrigues <a107320@alunos.uminho.pt>


Módulo para a realização da Tarefa 1 de LI1 em 2024/25.
-}
module Tarefa1 where

import LI12425
import Data.List (nub)

-- | Verifica se o estado do jogo é válido, garantindo que todos os elementos
-- (portais, inimigos, torres e base) estão corretamente posicionados e configurados
validaJogo :: Jogo -> Bool
validaJogo jogo =
  let mapa = mapaJogo jogo
      base = baseJogo jogo
      torres = torresJogo jogo
      portais = portaisJogo jogo
      inimigosEmJogo = inimigosJogo jogo
      inimigosPorLancar = concatMap inimigosOnda (concatMap ondasPortal portais)
      posBase = posicaoBase base
  in validaPortais mapa posBase torres portais &&
     validaInimigos mapa posBase torres inimigosEmJogo inimigosPorLancar &&
     validaTorres mapa torres &&
     validaBase mapa base torres portais


-- | Verifica se existe pelo menos um portal
validaPortaisExistem :: [Portal] -> Bool
validaPortaisExistem portais = not (null portais)

-- | Verifica se uma posição está dentro dos limites do mapa.
posicaoValida :: Mapa -> Int -> Int -> Bool
posicaoValida mapa linha coluna =
  linha >= 0 && linha < length mapa && coluna >= 0 && coluna < length (head mapa)

-- | Verifica se a posição no mapa está sobre um terreno de tipo 'Terra'.
posicaoSobreTerra :: Mapa -> Posicao -> Bool
posicaoSobreTerra mapa (x, y) =
  let linha = floor y
      coluna = floor x
   in posicaoValida mapa linha coluna && mapa !! linha !! coluna == Terra

-- | Verifica se todos os portais estão sobre terrenos de terra
validaPortaisSobreTerra :: Mapa -> [Portal] -> Bool
validaPortaisSobreTerra mapa = all (posicaoSobreTerra mapa . posicaoPortal)

-- | Verifica se duas posições são adjacentes
adjacentes :: Posicao -> [Posicao]
adjacentes (x,y) = [(x,y-1),(x,y+1),(x+1,y),(x-1,y)]

-- | Realiza uma busca em largura para verificar se há um caminho entre duas posições
caminhoLigando :: Mapa -> Posicao -> Posicao -> Bool
caminhoLigando mapa inicio fim = bfs [inicio] []
  where
    bfs [] _ = False
    bfs (pos: resto) visitados
      | pos == fim = True
      | pos `elem` visitados = bfs resto visitados
      | otherwise =
              let vizinhosValidos = filter (\(nx, ny) ->
                                          let l = floor ny
                                              c = floor nx
                                           in posicaoValida mapa l c && posicaoSobreTerra mapa (nx, ny)
                                       ) (adjacentes pos)
          in bfs (resto ++ vizinhosValidos) (pos : visitados)


-- | Valida se pelo menos um portal está ligado à base
validaCaminhoPortaisBase :: Mapa -> Posicao -> [Portal] -> Bool
validaCaminhoPortaisBase mapa posBase = any (\portal -> caminhoLigando mapa (posicaoPortal portal) posBase)

-- | Verifica se os portais não estão sobrepostos à base ou a torres
validaPortaisSemSobreposicao :: Posicao -> [Torre] -> [Portal] -> Bool
validaPortaisSemSobreposicao posBase torres = all (\portal ->
        let posPortal = posicaoPortal portal
        in posPortal /= posBase && not (any (\torre -> posicaoTorre torre == posPortal) torres)
      )

-- | Conta quantas ondas ativas existem num portal
ondasAtivas :: Portal -> Int
ondasAtivas portal = length $ filter (\onda -> entradaOnda onda <= 0) (ondasPortal portal)

-- | Valida que cada portal tem no máximo uma onda ativa
validaOndasPorPortal :: [Portal] -> Bool
validaOndasPorPortal = all (\portal -> ondasAtivas portal <= 1)

-- | Valida todos os critérios relacionados aos portais
validaPortais :: Mapa -> Posicao -> [Torre] -> [Portal] -> Bool
validaPortais mapa posBase torres portais =
  validaPortaisExistem portais &&
  validaPortaisSobreTerra mapa portais &&
  validaCaminhoPortaisBase mapa posBase portais &&
  validaPortaisSemSobreposicao posBase torres portais &&
  validaOndasPorPortal portais


-- | Verifica se todos os inimigos por lançar:
-- 1) Estão na posição do portal 
-- 2) Têm vida positiva 
-- 3) Não possuem projéteis ativos

validaInimigosPorLancar :: Posicao -> [Inimigo] -> Bool
validaInimigosPorLancar posPortal = all (\inimigo ->
        posicaoInimigo inimigo == posPortal  &&
        vidaInimigo inimigo > 0  &&
        null (projeteisInimigo inimigo)
      )

-- | Verifica se todos os inimigos em jogo estão sobre Terra 
validaInimigosSobreTerra :: Mapa -> [Inimigo] -> Bool
validaInimigosSobreTerra mapa =
  all (posicaoSobreTerra mapa . posicaoInimigo)


-- | Verifica se os inimigos não estão sobrepostos a torres.
validaInimigosSemSobreposicao :: [Torre] -> [Inimigo] -> Bool
validaInimigosSemSobreposicao torres = all (\inimigo -> all (\torre -> posicaoInimigo inimigo /= posicaoTorre torre) torres)

-- | Verifica se todos os inimigos têm velocidades não negativas 
validaVelocidadeInimigos :: [Inimigo] -> Bool
validaVelocidadeInimigos = all (\inimigo -> velocidadeInimigo inimigo >= 0)

-- | Verifica se a lista de projéteis ativos está "normalizada", ou seja:
--   1. Não há mais do que um projétil do mesmo tipo.
--   2. Não existem combinações inválidas de projéteis, como:
--      * 'Fogo' e 'Resina' simultaneamente.
--      * 'Fogo' e 'Gelo' simultaneamente.
validaProjeteisInimigo :: [Inimigo] -> Bool
validaProjeteisInimigo =
  all (\inimigo ->
        let tipos = map tipoProjetil (projeteisInimigo inimigo)
        in semDuplicados tipos && combinacaoInvalida tipos )

-- | Verifica se não há projéteis duplicados do mesmo tipo.
semDuplicados :: [TipoProjetil] -> Bool
semDuplicados tipos = length tipos == length (nub tipos)

-- | Verifica se não existem combinações inválidas de projéteis.
combinacaoInvalida :: [TipoProjetil] -> Bool
combinacaoInvalida tipos =
  not (Fogo `elem` tipos && Resina `elem` tipos ||
       Fogo `elem` tipos && Gelo `elem` tipos)


-- | Valida todos os critérios relacionados aos inimigos:
--   1. Valida os inimigos por lançar.
--   2. Garante que os inimigos em jogo estão sobre terra.
--   3. Verifica que não estão sobrepostos a torres.
--   4. Confirma que todos têm velocidades não negativas.
--   5. Valida a normalização da lista de projéteis ativos.

validaInimigos :: Mapa -> Posicao -> [Torre] -> [Inimigo] -> [Inimigo] -> Bool
validaInimigos mapa posPortal torres inimigosEmJogo inimigosPorLancar =
  validaInimigosPorLancar posPortal inimigosPorLancar &&
  validaInimigosSobreTerra mapa inimigosEmJogo &&
  validaInimigosSemSobreposicao torres inimigosEmJogo &&
  validaVelocidadeInimigos (inimigosEmJogo ++ inimigosPorLancar) &&
  validaProjeteisInimigo (inimigosEmJogo ++ inimigosPorLancar)


-- | Verifica se todas as torres estão posicionadas sobre terrenos do tipo Relva
validaTorresSobreRelva :: Mapa -> [Torre] -> Bool
validaTorresSobreRelva mapa =
  all (\torre ->
        let (x,y) = posicaoTorre torre
            linha = floor y
            coluna = floor x
        in posicaoValida mapa linha coluna && mapa !! linha !! coluna == Relva)

-- | Verifica se todas as torres têm um alcance positivo.
validaAlcanceTorres :: [Torre] -> Bool
validaAlcanceTorres = all (\torre -> alcanceTorre torre > 0)

-- | Verifica se todas as torres têm uma rajada com valor positivo.
validaRajadaTorres :: [Torre] -> Bool
validaRajadaTorres = all (\torre -> rajadaTorre torre > 0)

-- | Verifica se todas as torres têm um ciclo com valor não negativo.
validaCicloTorres :: [Torre] -> Bool
validaCicloTorres = all (\torre -> cicloTorre torre >= 0)

-- | Verifica se não há torres sobrepostas (posições duplicadas).
validaSobreposicaoTorres :: [Torre] -> Bool
validaSobreposicaoTorres torres =
  let posicoes = map posicaoTorre torres
  in length posicoes == length (nub posicoes)

-- | Critérios para Torres
-- 1. Torres devem estar posicionadas sobre relva.
-- 2. O alcance da torre deve ser um valor positivo.
-- 3. A rajada deve ser um valor positivo.
-- 4. O ciclo deve ser um valor não negativo.
-- 5. Torres não podem estar sobrepostas umas às outras.

validaTorres :: Mapa -> [Torre] -> Bool
validaTorres mapa torres =
  validaTorresSobreRelva mapa torres &&
  validaAlcanceTorres torres &&
  validaRajadaTorres torres &&
  validaCicloTorres torres &&
  validaSobreposicaoTorres torres

-- | Verifica se a base está colocada sobre Terra
validaBaseSobreTerra :: Mapa -> Base -> Bool
validaBaseSobreTerra mapa base =
  let (x,y) = posicaoBase base
      linha = floor y
      coluna = floor x
  in posicaoValida mapa linha coluna && mapa !! linha !! coluna == Terra

-- | Verifica se a base não tem créditos negativos
validaBaseCredito :: Base -> Bool
validaBaseCredito base = creditosBase base >= 0

-- | Verifica se a base não está sobreposta a nenhuma torre ou portal
validaSobreposicaoBase :: Base -> [Torre] -> [Portal] -> Bool
validaSobreposicaoBase base torres portais =
  let posBase = posicaoBase base
  in all (\torre -> posicaoTorre torre /= posBase) torres &&
     all (\portal -> posicaoPortal portal /= posBase) portais

-- | Valida todos os critérios relacionados à base
-- 1. Está colocada sobre Terra.
-- 2. Não tem crédito negativo.
-- 3. Não está sobreposta a nenhuma torre ou portal.
validaBase :: Mapa -> Base -> [Torre] -> [Portal] -> Bool
validaBase mapa base torres portais =
  validaBaseSobreTerra mapa base &&
  validaBaseCredito base &&
  validaSobreposicaoBase base torres portais
