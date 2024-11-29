{-|
Module      : Tarefa1
Description : Invariantes do Jogo
Copyright   : Pedro Miguel de Abreu Argainha <a104351@alunos.uminho.pt>
              Martim Amaral Silva Monteiro Rodrigues <a107320@alunos.uminho.pt>


Módulo para a realização da Tarefa 1 de LI1 em 2024/25.
-}
module Tarefa1 where

import LI12425


validaJogo :: Jogo -> Bool 
validaJogo = undefined

-- | Verifica se existe pelo menos um portal
validaPortaisExistem :: [Portal] -> Bool 
validaPortaisExistem portais = not (null portais)

posicaoValida :: Mapa -> Int -> Int -> Bool
posicaoValida mapa linha coluna =
  linha >= 0 && linha < length mapa && coluna >= 0 && coluna < length (head mapa)


-- | Verifica se a posição está sobre Terra
posicaoSobreTerra :: Mapa -> Posicao -> Bool
posicaoSobreTerra mapa (x, y) =
  let linha = floor y
      coluna = floor x
   in posicaoValida mapa linha coluna && (mapa !! linha !! coluna == Terra)


-- | Verifica se todos os portais estão sobre terrenos de terra
validaPortaisSobreTerra :: Mapa -> [Portal] -> Bool
validaPortaisSobreTerra mapa = all (\portal -> posicaoSobreTerra mapa (posicaoPortal portal))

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
validaCaminhoPortaisBase mapa posBase portais = 
    any (\portal -> caminhoLigando mapa (posicaoPortal portal) posBase) portais

-- | Verifica se os portais não estão sobrepostos à base ou a torres
validaPortaisSemSobreposicao :: Posicao -> [Torre] -> [Portal] -> Bool
validaPortaisSemSobreposicao posBase torres portais =
  all (\portal ->
        let posPortal = posicaoPortal portal
        in posPortal /= posBase && not (any (\torre -> posicaoTorre torre == posPortal) torres)
      ) portais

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
