{-|
Module      : Tarefa2
Description : Auxiliares do Jogo
Copyright   : Pedro Miguel de Abreu Argainha <a104351@alunos.uminho.pt>
              Martim Amaral Silva Monteiro Rodrigues <a107320@alunos.uminho.pt>
Módulo para a realização da Tarefa 2 de LI1 em 2024/25.
-}
module Tarefa2 where
import LI12425

{-|
Calcula a distância euclidiana entre dois pontos no plano.

== __Descrição:__
A função utiliza a fórmula da distância euclidiana para calcular a distância entre dois pontos `(x1, y1)` e `(x2, y2)`.

== __Exemplo de utilização:__
>>> distancia (0, 0) (3, 4)
5.0
>>> distancia (1, 1) (4, 5)
5.0
-}
distancia :: (Floating a) => (a, a) -> (a, a) -> a
distancia (x1, y1) (x2, y2) = sqrt ((x2 - x1) ** 2 + (y2 - y1) ** 2)


{-|
Identifica os inimigos que estão no alcance de uma torre.

== __Descrição:__
A função verifica a distância entre cada inimigo e uma torre, retornando uma lista dos inimigos que estão dentro do alcance da torre.

== __Exemplo de utilização:__
>>> let torre = Torre {posicaoTorre = (0, 0), alcanceTorre = 5.0, ...}
>>> let inimigos = [Inimigo {posicaoInimigo = (3, 4), ...}, Inimigo {posicaoInimigo = (6, 8), ...}]
>>> inimigosNoAlcance torre inimigos
[Inimigo {posicaoInimigo = (3, 4), ...}]
>>> let torreSemInimigos = Torre {posicaoTorre = (0, 0), alcanceTorre = 2.0, ...}
>>> inimigosNoAlcance torreSemInimigos inimigos
[]
-}
inimigosNoAlcance :: Torre -> [Inimigo] -> [Inimigo]
inimigosNoAlcance torre = verificaAlcance
  where
    verificaAlcance [] = []  -- Caso base: lista vazia, retorna vazia
    verificaAlcance (inimigo:resto)
      | distancia (posicaoTorre torre) (posicaoInimigo inimigo) <= alcanceTorre torre =
          inimigo : verificaAlcance resto  -- Inimigo no alcance, adiciona à lista
      | otherwise = verificaAlcance resto  -- Fora do alcance, ignora


{-|
Aplica dano a um inimigo baseado na torre.

== __Descrição:__
A função calcula a nova vida de um inimigo ao ser atingido por uma torre. O dano aplicado é subtraído da vida do inimigo, com o valor mínimo resultante sendo zero. Além disso, atualiza a lista de projéteis ativos no inimigo com base no projétil disparado pela torre.

== __Exemplo de utilização:__
>>> let torre = Torre {danoTorre = 10, projetilTorre = Projetil {tipoProjetil = Fogo, ...}, ...}
>>> let inimigo = Inimigo {vidaInimigo = 50, projeteisInimigo = []}
>>> atingeInimigo torre inimigo
Inimigo {vidaInimigo = 40, projeteisInimigo = [Projetil {tipoProjetil = Fogo, ...}]}

>>> let inimigoMorto = Inimigo {vidaInimigo = 5, projeteisInimigo = []}
>>> atingeInimigo torre inimigoMorto
Inimigo {vidaInimigo = 0, projeteisInimigo = [Projetil {tipoProjetil = Fogo, ...}]}
-}
atingeInimigo :: Torre -> Inimigo -> Inimigo
atingeInimigo torre inimigo =
    let danoAplicado = danoTorre torre -- Sempre aplica o dano da torre
        vidaRestante = max 0 (vidaInimigo inimigo - danoAplicado)
        projeteisAtualizados = atualizaSinergia (projetilTorre torre) (projeteisInimigo inimigo)
    in inimigo { vidaInimigo = vidaRestante, projeteisInimigo = projeteisAtualizados }

{-|
Calcula a nova vida de uma entidade após sofrer dano.

== __Descrição:__
A função subtrai o dano da vida atual da entidade. É responsabilidade da função chamar verificar se o dano não ultrapassa a vida disponível.

== __Exemplo de utilização:__
>>> novaVida 50 10
40.0
>>> novaVida 10 15
-5.0
-}
novaVida :: Float -> Float -> Float
novaVida vidaAtual dano = vidaAtual - dano


{-|
Remove todos os projéteis de um tipo específico da lista de projéteis ativos.

== __Descrição:__
A função filtra os projéteis ativos em um inimigo, removendo todos os projéteis de um tipo específico fornecido como argumento.

== __Exemplo de utilização:__
>>> let projeteis = [Projetil {tipoProjetil = Fogo, ...}, Projetil {tipoProjetil = Gelo, ...}]
>>> removeTipo Fogo projeteis
[Projetil {tipoProjetil = Gelo, ...}]
>>> removeTipo Gelo projeteis
[Projetil {tipoProjetil = Fogo, ...}]
>>> removeTipo Resina projeteis
[Projetil {tipoProjetil = Fogo, ...}, Projetil {tipoProjetil = Gelo, ...}]
-}
removeTipo :: TipoProjetil -> [Projetil] -> [Projetil]
removeTipo _ [] = []
removeTipo tipo (proj:resto) =
  if tipoProjetil proj == tipo
    then removeTipo tipo resto
    else proj : removeTipo tipo resto


{-|
Verifica se existe pelo menos um projétil de um tipo específico na lista.

== __Descrição:__
A função retorna `True` se houver pelo menos um projétil do tipo especificado na lista.

== __Exemplo de utilização:__
>>> let projeteis = [Projetil {tipoProjetil = Fogo, ...}, Projetil {tipoProjetil = Gelo, ...}]
>>> existe Fogo projeteis
True
>>> existe Resina projeteis
False
-}
existe :: TipoProjetil -> [Projetil] -> Bool
existe _ [] = False
existe tipo (proj:resto) =
  (tipoProjetil proj == tipo) || existe tipo resto

{-|
Dobra a duração do primeiro projétil de um tipo específico encontrado na lista.

== __Descrição:__
A função percorre a lista de projéteis e, ao encontrar o primeiro projétil do tipo especificado, dobra sua duração. Os outros projéteis permanecem inalterados.

== __Exemplo de utilização:__
>>> let projeteis = [Projetil {tipoProjetil = Fogo, duracaoProjetil = Finita 3}, Projetil {tipoProjetil = Gelo, ...}]
>>> dobraDuracao Fogo projeteis
[Projetil {tipoProjetil = Fogo, duracaoProjetil = Finita 6}, Projetil {tipoProjetil = Gelo, ...}]
>>> dobraDuracao Resina projeteis
[Projetil {tipoProjetil = Fogo, duracaoProjetil = Finita 3}, Projetil {tipoProjetil = Gelo, ...}]
-}
dobraDuracao :: TipoProjetil -> [Projetil] -> [Projetil]
dobraDuracao _ [] = []
dobraDuracao tipo (proj:resto) =
  if tipoProjetil proj == tipo
    then proj { duracaoProjetil = case duracaoProjetil proj of
                                    Finita d -> Finita (2 * d)
                                    _        -> duracaoProjetil proj } : resto
    else proj : dobraDuracao tipo resto

{-|
Combina a duração de projéteis do mesmo tipo em um único projétil.

== __Descrição:__
A função soma as durações de todos os projéteis do tipo especificado, criando um único projétil com a duração total. Os outros projéteis na lista permanecem inalterados.

== __Exemplo de utilização:__
>>> let projeteis = [Projetil {tipoProjetil = Fogo, duracaoProjetil = Finita 3}, Projetil {tipoProjetil = Fogo, duracaoProjetil = Finita 2}, Projetil {tipoProjetil = Gelo, ...}]
>>> combinaDuracaoProjetil Fogo projeteis
[Projetil {tipoProjetil = Fogo, duracaoProjetil = Finita 5}, Projetil {tipoProjetil = Gelo, ...}]
>>> combinaDuracaoProjetil Gelo projeteis
[Projetil {tipoProjetil = Gelo, duracaoProjetil = Finita 5}, Projetil {tipoProjetil = Fogo, duracaoProjetil = Finita 3}]
>>> combinaDuracaoProjetil Resina projeteis
[Projetil {tipoProjetil = Fogo, duracaoProjetil = Finita 3}, Projetil {tipoProjetil = Gelo, duracaoProjetil = Finita 5}]
-}
combinaDuracaoProjetil :: TipoProjetil -> [Projetil] -> [Projetil]
combinaDuracaoProjetil tipo projeteis =
  let (mesmoTipo, outros) = separaTipo tipo projeteis
      duracaoTotal = foldr (somaDuracao . duracaoProjetil) (Finita 0) mesmoTipo
  in if null mesmoTipo
        then outros -- Não há projéteis do mesmo tipo
        else Projetil tipo duracaoTotal : outros -- Combina em um único projétil


{-|
Atualiza a lista de projéteis de um inimigo com base nas regras de sinergia.

== __Descrição:__
A função aplica as seguintes regras de sinergia, na ordem de precedência:
1. Remove projéteis do tipo 'Fogo' e 'Gelo' simultaneamente, caso ambos estejam presentes.
2. Remove projéteis do tipo 'Resina' e dobra a duração de projéteis do tipo 'Fogo' caso ambos estejam presentes.
3. Combina a duração de projéteis do mesmo tipo, somando suas durações.
4. Adiciona o projétil da torre à lista caso ele ainda não exista.

== __Regras de Sinergia com Exemplos:__

- __Regra 1: Remove Fogo e Gelo__
  >>> atualizaSinergia (Projetil Fogo (Finita 5)) [Projetil Fogo (Finita 3), Projetil Gelo (Finita 5)]
  []

- __Regra 2: Remove Resina e dobra Fogo__
  >>> atualizaSinergia (Projetil Fogo (Finita 5)) [Projetil Fogo (Finita 3), Projetil Resina (Finita 5)]
  [Projetil Fogo (Finita 10)]

- __Regra 3: Combina duração__
  >>> atualizaSinergia (Projetil Fogo (Finita 5)) [Projetil Fogo (Finita 3), Projetil Fogo (Finita 2)]
  [Projetil Fogo (Finita 5)]

- __Regra 4: Adiciona novo projétil__
  >>> atualizaSinergia (Projetil Gelo (Finita 4)) [Projetil Fogo (Finita 3)]
  [Projetil Gelo (Finita 4), Projetil Fogo (Finita 3)]

== __Exemplo Geral:__
>>> let projTorre = Projetil Fogo (Finita 5)
>>> let projAtivos = [Projetil Fogo (Finita 3), Projetil Resina (Finita 5)]
>>> atualizaSinergia projTorre projAtivos
[Projetil Fogo (Finita 10)]

-}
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


{-|
Soma duas durações, considerando as regras para durações finitas e infinitas.

== __Descrição:__
A função combina duas durações de acordo com as seguintes regras:
1. Se ambas as durações forem finitas, a soma resulta em uma nova duração finita com o total combinado.
2. Se qualquer uma das durações for infinita, o resultado será `Infinita`.

== __Exemplo de utilização:__
>>> somaDuracao (Finita 3) (Finita 5)
Finita 8
>>> somaDuracao Infinita (Finita 5)
Infinita
>>> somaDuracao (Finita 3) Infinita
Infinita
-}
somaDuracao :: Duracao -> Duracao -> Duracao
somaDuracao (Finita t1) (Finita t2) = Finita (t1 + t2)
somaDuracao Infinita _              = Infinita
somaDuracao _ Infinita              = Infinita


{-|
Separa uma lista de projéteis em dois grupos: os que correspondem a um tipo específico e os restantes.

== __Descrição:__
A função percorre a lista de projéteis e divide em duas listas:
1. A primeira contém apenas os projéteis do tipo especificado.
2. A segunda contém os projéteis dos outros tipos.

== __Exemplo de utilização:__
>>> let projeteis = [Projetil {tipoProjetil = Fogo, ...}, Projetil {tipoProjetil = Gelo, ...}, Projetil {tipoProjetil = Fogo, ...}]
>>> separaTipo Fogo projeteis
([Projetil {tipoProjetil = Fogo, ...}, Projetil {tipoProjetil = Fogo, ...}], [Projetil {tipoProjetil = Gelo, ...}])
>>> separaTipo Resina projeteis
([], [Projetil {tipoProjetil = Fogo, ...}, Projetil {tipoProjetil = Gelo, ...}, Projetil {tipoProjetil = Fogo, ...}])
-}
separaTipo :: TipoProjetil -> [Projetil] -> ([Projetil], [Projetil])
separaTipo _ [] = ([], [])
separaTipo tipo (proj:resto)
  | tipoProjetil proj == tipo = let (iguais, diferentes) = separaTipo tipo resto
                                in (proj:iguais, diferentes)
  | otherwise = let (iguais, diferentes) = separaTipo tipo resto
                in (iguais, proj:diferentes)

{-|
Ativa o próximo inimigo a ser lançado por um portal.

== __Descrição:__
A função verifica a lista de ondas de um portal e move o próximo inimigo da primeira onda ativa para a lista de inimigos ativos. Se a primeira onda estiver vazia, ela é removida do portal. Caso não haja ondas no portal, o portal e a lista de inimigos ativos permanecem inalterados.

== __Comportamento:__
1. Se o portal não tiver ondas, retorna o portal e a lista de inimigos ativos como estão.
2. Se a primeira onda não tiver inimigos, remove a onda da lista.
3. Caso contrário, move o primeiro inimigo da onda para a lista de inimigos ativos e atualiza a lista de ondas do portal.

== __Exemplo de utilização:__
>>> let portal = Portal {posicaoPortal = (0, 0), ondasPortal = [Onda {inimigosOnda = [Inimigo {posicaoInimigo = (0, 0), ...}], ...}]}
>>> let inimigosAtivos = []
>>> ativaInimigo portal inimigosAtivos
(Portal {posicaoPortal = (0, 0), ondasPortal = [...]}, [Inimigo {posicaoInimigo = (0, 0), ...}])

>>> let portalSemOndas = Portal {posicaoPortal = (0, 0), ondasPortal = []}
>>> ativaInimigo portalSemOndas []
(Portal {posicaoPortal = (0, 0), ondasPortal = []}, [])

>>> let portalComOndaVazia = Portal {posicaoPortal = (0, 0), ondasPortal = [Onda {inimigosOnda = [], ...}]}
>>> ativaInimigo portalComOndaVazia []
(Portal {posicaoPortal = (0, 0), ondasPortal = []}, [])
-}
ativaInimigo :: Portal -> [Inimigo] -> (Portal, [Inimigo])
ativaInimigo portal inimigosAtivos =
  let ondas = ondasPortal portal
  in if null ondas
       then (portal, inimigosAtivos) -- Se não há ondas, retorna o portal como está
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


{-|
Verifica se o jogo terminou, seja pela vitória ou pela derrota do jogador.

== __Descrição:__
O jogo é considerado encerrado se o jogador venceu ou perdeu. A função utiliza as condições de `ganhouJogo` e `perdeuJogo` para determinar se o jogo chegou ao fim.

== __Exemplo de utilização:__
>>> let jogoVitoria = Jogo {inimigosJogo = [], portaisJogo = [...], baseJogo = Base {vidaBase = 10, ...}, ...}
>>> terminouJogo jogoVitoria
True
>>> let jogoDerrota = Jogo {baseJogo = Base {vidaBase = 0, ...}, ...}
>>> terminouJogo jogoDerrota
True
>>> let jogoEmProgresso = Jogo {inimigosJogo = [...], baseJogo = Base {vidaBase = 10, ...}, ...}
>>> terminouJogo jogoEmProgresso
False
-}
terminouJogo :: Jogo -> Bool
terminouJogo jogo = ganhouJogo jogo || perdeuJogo jogo

{-|
Verifica se o jogador venceu o jogo.

== __Descrição:__
O jogador é considerado vencedor se:
1. Não há inimigos ativos.
2. Não há inimigos por lançar em nenhum portal.
3. A base possui vida positiva.

== __Exemplo de utilização:__
>>> let jogoVitoria = Jogo {inimigosJogo = [], portaisJogo = [...], baseJogo = Base {vidaBase = 10, ...}, ...}
>>> ganhouJogo jogoVitoria
True
>>> let jogoSemVitoria = Jogo {inimigosJogo = [...], baseJogo = Base {vidaBase = 10, ...}, ...}
>>> ganhouJogo jogoSemVitoria
False
-}
ganhouJogo :: Jogo -> Bool
ganhouJogo jogo =
  null (inimigosJogo jogo) && -- Sem inimigos ativos
  all (all (null . inimigosOnda) . ondasPortal) (portaisJogo jogo) && -- Sem inimigos por lançar
  vidaBase (baseJogo jogo) > 0 -- Vida da base positiva

{-|
Verifica se o jogador perdeu o jogo.

== __Descrição:__
O jogador é considerado derrotado se a vida da base for menor ou igual a zero.

== __Exemplo de utilização:__
>>> let jogoDerrota = Jogo {baseJogo = Base {vidaBase = 0, ...}, ...}
>>> perdeuJogo jogoDerrota
True
>>> let jogoEmProgresso = Jogo {baseJogo = Base {vidaBase = 10, ...}, ...}
>>> perdeuJogo jogoEmProgresso
False
-}
perdeuJogo :: Jogo -> Bool
perdeuJogo jogo = vidaBase (baseJogo jogo) <= 0 -- Base sem vida
