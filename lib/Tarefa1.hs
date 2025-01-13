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

{-|
Verifica se o estado do jogo é válido, garantindo que todos os elementos 
(portais, inimigos, torres e base) estão corretamente posicionados e configurados.

== __Descrição:__
A função valida se:
1. Todos os portais estão em posições válidas e conectados à base.
2. Os inimigos, tanto os já em jogo quanto os que ainda serão lançados, estão corretamente configurados.
3. Todas as torres estão em posições válidas e seguem as restrições do mapa.
4. A base está posicionada corretamente e com valores válidos de vida e créditos.

== __Exemplo de utilização:__
>>> let jogo = Jogo {...}
>>> validaJogo jogo
True

-}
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

{-|
Verifica se existe pelo menos um portal na lista de portais.

== __Descrição:__
A função retorna `True` se a lista de portais não estiver vazia; caso contrário, retorna `False`.

== __Exemplo de utilização:__
>>> validaPortaisExistem []
False
>>> validaPortaisExistem [Portal {posicaoPortal = (0, 0), ondasPortal = []}]
True

-}
validaPortaisExistem :: [Portal] -> Bool
validaPortaisExistem portais = not (null portais)

{-|
Verifica se uma posição está dentro dos limites do mapa.

== __Descrição:__
A função verifica se a linha e a coluna fornecidas estão dentro dos limites válidos de um mapa. 
Os índices devem ser maiores ou iguais a zero e menores do que o número de linhas e colunas do mapa.

== __Exemplo de utilização:__
>>> let mapa = [[Relva, Terra], [Agua, Relva]]
>>> posicaoValida mapa 0 1
True
>>> posicaoValida mapa 2 0
False

-}
posicaoValida :: Mapa -> Int -> Int -> Bool
posicaoValida mapa linha coluna =
  linha >= 0 && linha < length mapa && coluna >= 0 && coluna < length (head mapa)

{-|
Verifica se a posição no mapa está sobre um terreno do tipo 'Terra'.

== __Descrição:__
A função determina se uma posição `(x, y)` está dentro dos limites do mapa e, ao mesmo tempo, se o terreno correspondente é do tipo `Terra`.

== __Exemplo de utilização:__
>>> let mapa = [[Relva, Terra], [Agua, Terra]]
>>> posicaoSobreTerra mapa (1.0, 0.0)
True
>>> posicaoSobreTerra mapa (0.0, 0.0)
False
-}
posicaoSobreTerra :: Mapa -> Posicao -> Bool
posicaoSobreTerra mapa (x, y) =
  let linha = floor y
      coluna = floor x
   in posicaoValida mapa linha coluna && mapa !! linha !! coluna == Terra

{-|
Verifica se todos os portais estão posicionados sobre terrenos do tipo 'Terra'.

== __Descrição:__
A função verifica cada portal em uma lista para garantir que sua posição está sobre o tipo de terreno 'Terra' no mapa.

== __Exemplo de utilização:__
>>> let mapa = [[Relva, Terra], [Agua, Terra]]
>>> let portais = [Portal {posicaoPortal = (1, 0), ondasPortal = []}]
>>> validaPortaisSobreTerra mapa portais
True
>>> let portaisInvalidos = [Portal {posicaoPortal = (0, 0), ondasPortal = []}]
>>> validaPortaisSobreTerra mapa portaisInvalidos
False
-}
validaPortaisSobreTerra :: Mapa -> [Portal] -> Bool
validaPortaisSobreTerra mapa = all (posicaoSobreTerra mapa . posicaoPortal)

{-|
Retorna uma lista de posições adjacentes a uma posição específica.

== __Descrição:__
Para uma posição `(x, y)`, a função retorna as quatro posições adjacentes que são:
1. Acima: `(x, y-1)`
2. Abaixo: `(x, y+1)`
3. Direita: `(x+1, y)`
4. Esquerda: `(x-1, y)`

== __Exemplo de utilização:__
>>> adjacentes (2, 2)
[(2,1),(2,3),(3,2),(1,2)]
>>> adjacentes (0, 0)
[(0,-1),(0,1),(1,0),(-1,0)]
-}
adjacentes :: Posicao -> [Posicao]
adjacentes (x,y) = [(x,y-1),(x,y+1),(x+1,y),(x-1,y)]


{-|
Realiza uma busca em largura (BFS) para verificar se existe um caminho entre duas posições no mapa.

== __Descrição:__
A função utiliza um algoritmo de busca em largura (BFS) para determinar se há um caminho válido entre a posição inicial e a posição final. O caminho é considerado válido se:

1. Todas as posições no caminho estão dentro dos limites do mapa.
2. Todas as posições pertencem a terrenos do tipo 'Terra'.

== __Exemplo de utilização:__
>>> let mapa = [[Terra, Relva], [Terra, Terra]]
>>> caminhoLigando mapa (0, 0) (1, 1)
True
>>> caminhoLigando mapa (0, 1) (1, 1)
False
-}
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


{-|
Verifica se pelo menos um portal está conectado à base por um caminho válido.

== __Descrição:__
A função verifica se existe pelo menos um portal na lista de portais que possui um caminho válido até a posição da base. Um caminho é considerado válido se:

1. Todas as posições no caminho estão dentro dos limites do mapa.
2. Todas as posições pertencem a terrenos do tipo 'Terra'.

== __Exemplo de utilização:__
>>> let mapa = [[Terra, Relva], [Terra, Terra]]
>>> let base = (1, 1)
>>> let portais = [Portal {posicaoPortal = (0, 0), ondasPortal = []}]
>>> validaCaminhoPortaisBase mapa base portais
True
>>> let portaisInvalidos = [Portal {posicaoPortal = (0, 1), ondasPortal = []}]
>>> validaCaminhoPortaisBase mapa base portaisInvalidos
False
-}
validaCaminhoPortaisBase :: Mapa -> Posicao -> [Portal] -> Bool
validaCaminhoPortaisBase mapa posBase = any (\portal -> caminhoLigando mapa (posicaoPortal portal) posBase)


{-|
Verifica se os portais não estão sobrepostos à base ou às torres.

== __Descrição:__
A função verifica se nenhum portal está posicionado na mesma posição que a base ou que qualquer torre.

== __Exemplo de utilização:__
>>> let base = (1, 1)
>>> let torres = [Torre {posicaoTorre = (0, 0), ...}]
>>> let portais = [Portal {posicaoPortal = (0, 1), ondasPortal = []}]
>>> validaPortaisSemSobreposicao base torres portais
True
>>> let portaisSobrepostos = [Portal {posicaoPortal = (0, 0), ondasPortal = []}]
>>> validaPortaisSemSobreposicao base torres portaisSobrepostos
False
-}
validaPortaisSemSobreposicao :: Posicao -> [Torre] -> [Portal] -> Bool
validaPortaisSemSobreposicao posBase torres = all (\portal ->
        let posPortal = posicaoPortal portal
        in posPortal /= posBase && not (any (\torre -> posicaoTorre torre == posPortal) torres)
      )

{-|
Conta quantas ondas ativas existem em um portal.

== __Descrição:__
A função considera uma onda ativa se o valor de 'entradaOnda' for menor ou igual a zero.

== __Exemplo de utilização:__
>>> let portal = Portal { posicaoPortal = (0, 0), ondasPortal = [Onda {entradaOnda = 0, ...}, Onda {entradaOnda = 10, ...}] }
>>> ondasAtivas portal
1
>>> let portalSemOndasAtivas = Portal { posicaoPortal = (0, 0), ondasPortal = [Onda {entradaOnda = 5, ...}] }
>>> ondasAtivas portalSemOndasAtivas
0
-}
ondasAtivas :: Portal -> Int
ondasAtivas portal = length $ filter (\onda -> entradaOnda onda <= 0) (ondasPortal portal)

{-|
Valida que cada portal tem no máximo uma onda ativa.

== __Descrição:__
A função verifica se nenhum portal na lista possui mais de uma onda ativa. 
Um portal é considerado válido nesse critério se o número de ondas ativas for menor ou igual a 1.

== __Exemplo de utilização:__
>>> let portal1 = Portal { posicaoPortal = (0, 0), ondasPortal = [Onda {entradaOnda = 0, ...}, Onda {entradaOnda = 10, ...}] }
>>> let portal2 = Portal { posicaoPortal = (1, 1), ondasPortal = [Onda {entradaOnda = 5, ...}] }
>>> validaOndasPorPortal [portal1, portal2]
True
>>> let portalInvalido = Portal { posicaoPortal = (0, 0), ondasPortal = [Onda {entradaOnda = 0, ...}, Onda {entradaOnda = -5, ...}] }
>>> validaOndasPorPortal [portal1, portalInvalido]
False
-}
validaOndasPorPortal :: [Portal] -> Bool
validaOndasPorPortal = all (\portal -> ondasAtivas portal <= 1)

{-|
Valida todos os critérios relacionados aos portais.

== __Descrição:__
A função verifica se os portais atendem a todos os seguintes critérios:
1. Existe pelo menos um portal.
2. Todos os portais estão sobre terrenos do tipo 'Terra'.
3. Pelo menos um portal possui um caminho válido até a base.
4. Nenhum portal está sobreposto à base ou a torres.
5. Cada portal possui no máximo uma onda ativa.

== __Exemplo de utilização:__
>>> let mapa = [[Terra, Terra], [Relva, Terra]]
>>> let base = (1, 1)
>>> let portal1 = Portal { posicaoPortal = (0, 0), ondasPortal = [Onda {entradaOnda = 0, ...}] }
>>> let portal2 = Portal { posicaoPortal = (1, 0), ondasPortal = [Onda {entradaOnda = 5, ...}] }
>>> validaPortais mapa base [] [portal1, portal2]
True
>>> let portalInvalido = Portal { posicaoPortal = (1, 1), ondasPortal = [Onda {entradaOnda = -5, ...}] }
>>> validaPortais mapa base [] [portal1, portalInvalido]
False
-}
validaPortais :: Mapa -> Posicao -> [Torre] -> [Portal] -> Bool
validaPortais mapa posBase torres portais =
  validaPortaisExistem portais &&
  validaPortaisSobreTerra mapa portais &&
  validaCaminhoPortaisBase mapa posBase portais &&
  validaPortaisSemSobreposicao posBase torres portais &&
  validaOndasPorPortal portais

{-|
Verifica se todos os inimigos por lançar atendem aos seguintes critérios:
1. Estão na posição do portal associado.
2. Possuem vida positiva.
3. Não possuem projéteis ativos.

== __Descrição:__
A função valida os inimigos que ainda não foram lançados por um portal, verificando se suas configurações iniciais estão corretas.

== __Exemplo de utilização:__
>>> let inimigos = [Inimigo {posicaoInimigo = (0, 0), vidaInimigo = 50, projeteisInimigo = []}]
>>> validaInimigosPorLancar (0, 0) inimigos
True
>>> let inimigosInvalidos = [Inimigo {posicaoInimigo = (1, 1), vidaInimigo = -10, projeteisInimigo = []}]
>>> validaInimigosPorLancar (0, 0) inimigosInvalidos
False
-}
validaInimigosPorLancar :: Posicao -> [Inimigo] -> Bool
validaInimigosPorLancar posPortal = all (\inimigo ->
        posicaoInimigo inimigo == posPortal  &&
        vidaInimigo inimigo > 0  &&
        null (projeteisInimigo inimigo)
      )

{-|
Verifica se todos os inimigos em jogo estão sobre terrenos do tipo 'Terra'.

== __Descrição:__
A função valida se a posição de cada inimigo em jogo corresponde a um terreno do tipo 'Terra'. 
Isso garante que os inimigos não estão se movendo em terrenos inválidos, como 'Relva' ou 'Agua'.

== __Exemplo de utilização:__
>>> let mapa = [[Terra, Relva], [Terra, Terra]]
>>> let inimigos = [Inimigo {posicaoInimigo = (0, 0), ...}]
>>> validaInimigosSobreTerra mapa inimigos
True
>>> let inimigosInvalidos = [Inimigo {posicaoInimigo = (0, 1), ...}]
>>> validaInimigosSobreTerra mapa inimigosInvalidos
False
-}
validaInimigosSobreTerra :: Mapa -> [Inimigo] -> Bool
validaInimigosSobreTerra mapa =
  all (posicaoSobreTerra mapa . posicaoInimigo)

{-|
Verifica se os inimigos não estão sobrepostos às torres.

== __Descrição:__
A função valida se a posição de cada inimigo é diferente da posição de todas as torres. Isso garante que não há sobreposição entre inimigos e torres.

== __Exemplo de utilização:__
>>> let torres = [Torre {posicaoTorre = (0, 0), ...}]
>>> let inimigos = [Inimigo {posicaoInimigo = (1, 1), ...}]
>>> validaInimigosSemSobreposicao torres inimigos
True
>>> let inimigosSobrepostos = [Inimigo {posicaoInimigo = (0, 0), ...}]
>>> validaInimigosSemSobreposicao torres inimigosSobrepostos
False
-}
validaInimigosSemSobreposicao :: [Torre] -> [Inimigo] -> Bool
validaInimigosSemSobreposicao torres = all (\inimigo -> all (\torre -> posicaoInimigo inimigo /= posicaoTorre torre) torres)
{-|
Verifica se todos os inimigos possuem velocidades não negativas.

== __Descrição:__
A função valida se a velocidade de cada inimigo é maior ou igual a zero. Velocidades negativas são consideradas inválidas.

== __Exemplo de utilização:__
>>> let inimigos = [Inimigo {velocidadeInimigo = 1.0, ...}]
>>> validaVelocidadeInimigos inimigos
True
>>> let inimigosInvalidos = [Inimigo {velocidadeInimigo = -1.0, ...}]
>>> validaVelocidadeInimigos inimigosInvalidos
False
-}
validaVelocidadeInimigos :: [Inimigo] -> Bool
validaVelocidadeInimigos = all (\inimigo -> velocidadeInimigo inimigo >= 0)

{-|
Verifica se a lista de projéteis ativos em cada inimigo está normalizada.

== __Descrição:__
A função valida se:
1. Não existem projéteis duplicados do mesmo tipo.
2. Não existem combinações inválidas de projéteis, como:
   - 'Fogo' e 'Resina' simultaneamente.
   - 'Fogo' e 'Gelo' simultaneamente.

== __Exemplo de utilização:__
>>> let inimigos = [Inimigo {projeteisInimigo = [Projetil {tipoProjetil = Fogo, ...}], ...}]
>>> validaProjeteisInimigo inimigos
True
>>> let inimigosInvalidos = [Inimigo {projeteisInimigo = [Projetil {tipoProjetil = Fogo, ...}, Projetil {tipoProjetil = Gelo, ...}], ...}]
>>> validaProjeteisInimigo inimigosInvalidos
False
-}
validaProjeteisInimigo :: [Inimigo] -> Bool
validaProjeteisInimigo =
  all (\inimigo ->
          let tipos = map tipoProjetil (projeteisInimigo inimigo)
          in semDuplicados tipos && combinacaoInvalida tipos )

{-|
Verifica se não há projéteis duplicados do mesmo tipo.

== __Descrição:__
A função retorna `True` se todos os tipos de projéteis em uma lista forem únicos.

== __Exemplo de utilização:__
>>> semDuplicados [Fogo, Gelo, Resina]
True
>>> semDuplicados [Fogo, Fogo, Resina]
False
-}
semDuplicados :: [TipoProjetil] -> Bool
semDuplicados tipos = length tipos == length (nub tipos)

{-|
Verifica se não existem combinações inválidas de projéteis em uma lista.

== __Descrição:__
As combinações inválidas incluem:
- 'Fogo' e 'Resina' simultaneamente.
- 'Fogo' e 'Gelo' simultaneamente.

== __Exemplo de utilização:__
>>> combinacaoInvalida [Fogo, Resina]
False
>>> combinacaoInvalida [Fogo, Gelo]
False
>>> combinacaoInvalida [Fogo]
True
-}
combinacaoInvalida :: [TipoProjetil] -> Bool
combinacaoInvalida tipos =
  not (Fogo `elem` tipos && Resina `elem` tipos ||
       Fogo `elem` tipos && Gelo `elem` tipos)

{-|
Valida todos os critérios relacionados aos inimigos.

== __Descrição:__
A função realiza as seguintes validações:
1. Verifica se os inimigos por lançar atendem aos critérios definidos.
2. Garante que os inimigos em jogo estão sobre terrenos do tipo 'Terra'.
3. Confirma que os inimigos em jogo não estão sobrepostos a torres.
4. Valida que todos os inimigos possuem velocidades não negativas.
5. Verifica que a lista de projéteis ativos dos inimigos está normalizada.

== __Exemplo de utilização:__
>>> let mapa = [[Terra, Relva], [Terra, Terra]]
>>> let inimigos = [Inimigo {posicaoInimigo = (0, 0), ...}]
>>> validaInimigos mapa (0, 0) [] inimigos []
True
>>> let inimigosInvalidos = [Inimigo {posicaoInimigo = (1, 1), velocidadeInimigo = -1, ...}]
>>> validaInimigos mapa (0, 0) [] inimigosInvalidos []
False
-}
validaInimigos :: Mapa -> Posicao -> [Torre] -> [Inimigo] -> [Inimigo] -> Bool
validaInimigos mapa posPortal torres inimigosEmJogo inimigosPorLancar =
  validaInimigosPorLancar posPortal inimigosPorLancar &&
  validaInimigosSobreTerra mapa inimigosEmJogo &&
  validaInimigosSemSobreposicao torres inimigosEmJogo &&
  validaVelocidadeInimigos (inimigosEmJogo ++ inimigosPorLancar) &&
  validaProjeteisInimigo (inimigosEmJogo ++ inimigosPorLancar)

{-|
Verifica se todas as torres estão posicionadas sobre terrenos do tipo 'Relva'.

== __Descrição:__
A função verifica se a posição de cada torre corresponde a um terreno válido do tipo 'Relva' no mapa. 
Torres só podem ser posicionadas em terrenos do tipo 'Relva'.

== __Exemplo de utilização:__
>>> let mapa = [[Relva, Terra], [Relva, Relva]]
>>> let torres = [Torre {posicaoTorre = (0, 0), ...}]
>>> validaTorresSobreRelva mapa torres
True
>>> let torresInvalidas = [Torre {posicaoTorre = (0, 1), ...}]
>>> validaTorresSobreRelva mapa torresInvalidas
False
-}
validaTorresSobreRelva :: Mapa -> [Torre] -> Bool
validaTorresSobreRelva mapa =
  all (\torre ->
        let (x,y) = posicaoTorre torre
            linha = floor y
            coluna = floor x
        in posicaoValida mapa linha coluna && mapa !! linha !! coluna == Relva)

{-|
Verifica se todas as torres possuem um alcance positivo.

== __Descrição:__
A função valida se o alcance de cada torre é maior que zero, garantindo que cada torre tem um alcance válido para atingir inimigos.

== __Exemplo de utilização:__
>>> let torres = [Torre {alcanceTorre = 5.0, ...}]
>>> validaAlcanceTorres torres
True
>>> let torresInvalidas = [Torre {alcanceTorre = -1.0, ...}]
>>> validaAlcanceTorres torresInvalidas
False
-}
validaAlcanceTorres :: [Torre] -> Bool
validaAlcanceTorres = all (\torre -> alcanceTorre torre > 0)

{-|
Verifica se todas as torres possuem uma rajada com valor positivo.

== __Descrição:__
A função valida se o número de inimigos que cada torre pode atingir simultaneamente (rajada) é maior que zero.

== __Exemplo de utilização:__
>>> let torres = [Torre {rajadaTorre = 3, ...}]
>>> validaRajadaTorres torres
True
>>> let torresInvalidas = [Torre {rajadaTorre = 0, ...}]
>>> validaRajadaTorres torresInvalidas
False
-}
validaRajadaTorres :: [Torre] -> Bool
validaRajadaTorres = all (\torre -> rajadaTorre torre > 0)

{-|
Verifica se todas as torres possuem um ciclo com valor não negativo.

== __Descrição:__
A função valida se o tempo de espera entre os disparos de cada torre (ciclo) é maior ou igual a zero. 
Um valor negativo para o ciclo é considerado inválido.

== __Exemplo de utilização:__
>>> let torres = [Torre {cicloTorre = 1.0, ...}]
>>> validaCicloTorres torres
True
>>> let torresInvalidas = [Torre {cicloTorre = -1.0, ...}]
>>> validaCicloTorres torresInvalidas
False
-}
validaCicloTorres :: [Torre] -> Bool
validaCicloTorres = all (\torre -> cicloTorre torre >= 0)

{-|
Verifica se não há torres sobrepostas, ou seja, torres na mesma posição.

== __Descrição:__
A função valida se todas as torres possuem posições únicas. Se houver duas ou mais torres na mesma posição, a validação falha.

== __Exemplo de utilização:__
>>> let torres = [Torre {posicaoTorre = (0, 0), ...}, Torre {posicaoTorre = (1, 1), ...}]
>>> validaSobreposicaoTorres torres
True
>>> let torresSobrepostas = [Torre {posicaoTorre = (0, 0), ...}, Torre {posicaoTorre = (0, 0), ...}]
>>> validaSobreposicaoTorres torresSobrepostas
False
-}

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

{-|
Valida todos os critérios relacionados às torres.

== __Descrição:__
A função verifica os seguintes critérios para as torres:
1. Todas as torres estão posicionadas sobre terrenos do tipo 'Relva'.
2. Todas as torres possuem alcance positivo.
3. Todas as torres têm uma rajada com valor positivo.
4. Todas as torres possuem um ciclo com valor não negativo.
5. Nenhuma torre está sobreposta a outra.

== __Exemplo de utilização:__
>>> let mapa = [[Relva, Relva], [Relva, Terra]]
>>> let torres = [Torre {posicaoTorre = (0, 0), alcanceTorre = 2, ...}]
>>> validaTorres mapa torres
True
>>> let torresInvalidas = [Torre {posicaoTorre = (0, 1), alcanceTorre = -1, ...}]
>>> validaTorres mapa torresInvalidas
False
-}
validaTorres :: Mapa -> [Torre] -> Bool
validaTorres mapa torres =
  validaTorresSobreRelva mapa torres &&
  validaAlcanceTorres torres &&
  validaRajadaTorres torres &&
  validaCicloTorres torres &&
  validaSobreposicaoTorres torres


{-|
Verifica se a base está posicionada sobre um terreno do tipo 'Terra'.

== __Descrição:__
A função valida se a posição da base está dentro dos limites do mapa e se o terreno correspondente é do tipo 'Terra'.

== __Exemplo de utilização:__
>>> let mapa = [[Terra, Relva], [Terra, Terra]]
>>> let base = Base {posicaoBase = (0, 0), ...}
>>> validaBaseSobreTerra mapa base
True
>>> let baseInvalida = Base {posicaoBase = (0, 1), ...}
>>> validaBaseSobreTerra mapa baseInvalida
False
-}
validaBaseSobreTerra :: Mapa -> Base -> Bool
validaBaseSobreTerra mapa base =
  let (x,y) = posicaoBase base
      linha = floor y
      coluna = floor x
  in posicaoValida mapa linha coluna && mapa !! linha !! coluna == Terra

{-|
Verifica se a base não possui créditos negativos.

== __Descrição:__
A função valida se o valor de créditos da base é maior ou igual a zero.

== __Exemplo de utilização:__
>>> let base = Base {creditosBase = 100, ...}
>>> validaBaseCredito base
True
>>> let baseInvalida = Base {creditosBase = -50, ...}
>>> validaBaseCredito baseInvalida
False
-}
validaBaseCredito :: Base -> Bool
validaBaseCredito base = creditosBase base >= 0

{-|
Verifica se a base não está sobreposta a nenhuma torre ou portal.

== __Descrição:__
A função valida se a posição da base não coincide com a posição de nenhuma torre ou portal.

== __Exemplo de utilização:__
>>> let base = Base {posicaoBase = (0, 0), ...}
>>> let torres = [Torre {posicaoTorre = (1, 1), ...}]
>>> let portais = [Portal {posicaoPortal = (2, 2), ...}]
>>> validaSobreposicaoBase base torres portais
True
>>> let baseSobreposta = Base {posicaoBase = (1, 1), ...}
>>> validaSobreposicaoBase baseSobreposta torres portais
False
-}
validaSobreposicaoBase :: Base -> [Torre] -> [Portal] -> Bool
validaSobreposicaoBase base torres portais =
  let posBase = posicaoBase base
  in all (\torre -> posicaoTorre torre /= posBase) torres &&
     all (\portal -> posicaoPortal portal /= posBase) portais

{-|
Valida todos os critérios relacionados à base.

== __Descrição:__
A função verifica os seguintes critérios:
1. A base está posicionada sobre terrenos do tipo 'Terra'.
2. A base possui créditos não negativos.
3. A base não está sobreposta a nenhuma torre ou portal.

== __Exemplo de utilização:__
>>> let mapa = [[Terra, Relva], [Terra, Terra]]
>>> let base = Base {posicaoBase = (0, 0), creditosBase = 100, ...}
>>> let torres = [Torre {posicaoTorre = (1, 1), ...}]
>>> let portais = [Portal {posicaoPortal = (2, 2), ...}]
>>> validaBase mapa base torres portais
True
>>> let baseInvalida = Base {posicaoBase = (0, 1), creditosBase = -10, ...}
>>> validaBase mapa baseInvalida torres portais
False
-}
validaBase :: Mapa -> Base -> [Torre] -> [Portal] -> Bool
validaBase mapa base torres portais =
  validaBaseSobreTerra mapa base &&
  validaBaseCredito base &&
  validaSobreposicaoBase base torres portais
