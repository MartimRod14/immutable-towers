-- | Testes da Tarefa 2
-- Este módulo contém testes para as funções implementadas na Tarefa 2,
-- verificando comportamentos como cálculo de distância, sinergias entre projéteis,
-- alcance de torres, ataques a inimigos e término do jogo.
module Tarefa2Spec (testesTarefa2) where

import Test.HUnit
import LI12425
import Tarefa2

-- | Exemplos de posições
-- Estas posições são usadas para testar funções que dependem de coordenadas.
posicao1, posicao2, posicao3 :: Posicao
posicao1 = (0.0, 0.0) -- Origem
posicao2 = (3.0, 4.0) -- Distância de 5.0 em relação à origem
posicao3 = (1.0, 1.0) -- Distância de aproximadamente 1.41 em relação à origem

-- | Exemplos de projéteis
-- Projéteis de diferentes tipos com durações finitas.
projFogo, projGelo, projResina :: Projetil
projFogo = Projetil Fogo (Finita 5)
projGelo = Projetil Gelo (Finita 3)
projResina = Projetil Resina (Finita 2)

-- | Exemplos de inimigos
-- Inimigos posicionados em diferentes coordenadas, com vida, velocidade e projéteis associados.
inimigo1, inimigo2 :: Inimigo
inimigo1 = Inimigo posicao2 Norte 100 1 10 5 [projFogo]
inimigo2 = Inimigo posicao3 Este 50 2 5 10 [projGelo]

-- | Exemplos de torres
-- Torres com diferentes alcances e projéteis.
torre3, torre2 :: Torre
torre3 = Torre { posicaoTorre = posicao1, danoTorre = 20, alcanceTorre = 5, rajadaTorre = 1, cicloTorre = 1, tempoTorre = 0, projetilTorre = projFogo }
torre2 = Torre { posicaoTorre = posicao1, danoTorre = 15, alcanceTorre = 2, rajadaTorre = 1, cicloTorre = 1, tempoTorre = 0, projetilTorre = projGelo }

-- | Exemplos de jogos
-- Jogos em diferentes estados: vitória, derrota ou em progresso.
jogoVitoria, jogoDerrota, jogoContinua :: Jogo

-- | Exemplo de vitória
-- O jogador vence quando não há inimigos ativos ou por lançar e a base possui vida positiva.
jogoVitoria = Jogo
  { baseJogo = Base { vidaBase = 100, posicaoBase = (1, 1), creditosBase = 50 }
  , portaisJogo = [Portal { posicaoPortal = (0.5, 0.5), ondasPortal = [Onda { inimigosOnda = [], cicloOnda = 0, tempoOnda = 0, entradaOnda = 0 }] }]
  , torresJogo = []
  , mapaJogo = [[Relva, Terra], [Agua, Relva]]
  , inimigosJogo = []
  , lojaJogo = []
  }

-- | Exemplo de derrota
-- O jogador perde quando a vida da base é menor ou igual a 0.
jogoDerrota = Jogo
  { baseJogo = Base { vidaBase = 0, posicaoBase = (1, 1), creditosBase = 50 }
  , portaisJogo = [Portal { posicaoPortal = (0.5, 0.5), ondasPortal = [Onda { inimigosOnda = [], cicloOnda = 0, tempoOnda = 0, entradaOnda = 0 }] }]
  , torresJogo = []
  , mapaJogo = [[Relva, Terra], [Agua, Relva]]
  , inimigosJogo = [Inimigo { posicaoInimigo = (0.5, 0.5), direcaoInimigo = Norte, vidaInimigo = 10, velocidadeInimigo = 1, ataqueInimigo = 5, butimInimigo = 10, projeteisInimigo = [] }]
  , lojaJogo = []
  }

-- | Exemplo de jogo em progresso
-- O jogo ainda não terminou pois há inimigos ativos ou por lançar e a base possui vida positiva.
jogoContinua = Jogo
  { baseJogo = Base { vidaBase = 100, posicaoBase = (1, 1), creditosBase = 50 }
  , portaisJogo = [Portal { posicaoPortal = (0.5, 0.5), ondasPortal = [Onda { inimigosOnda = [Inimigo { posicaoInimigo = (0.5, 0.5), direcaoInimigo = Norte, vidaInimigo = 10, velocidadeInimigo = 1, ataqueInimigo = 5, butimInimigo = 10, projeteisInimigo = [] }], cicloOnda = 0, tempoOnda = 0, entradaOnda = 0 }] }]
  , torresJogo = []
  , mapaJogo = [[Relva, Terra], [Agua, Relva]]
  , inimigosJogo = [Inimigo { posicaoInimigo = (1.0, 1.0), direcaoInimigo = Norte, vidaInimigo = 10, velocidadeInimigo = 1, ataqueInimigo = 5, butimInimigo = 10, projeteisInimigo = [] }]
  , lojaJogo = []
  }

-- | Testes da Tarefa 2
-- Testes unitários para verificar o comportamento das funções implementadas na Tarefa 2.
testesTarefa2 :: Test
testesTarefa2 = TestLabel "Testes Tarefa 2" $
  test
    [ -- | Teste: Distância entre posições
      -- Verifica o cálculo correto da distância entre dois pontos.
      "Distância entre (0,0) e (3,4)" ~: 5.0 ~=? distancia posicao1 posicao2,
      "Distância entre (0,0) e (1,1)" ~: sqrt 2 ~=? distancia posicao1 posicao3,

      -- | Teste: Inimigos no alcance de torres
      -- Verifica se as funções retornam corretamente os inimigos dentro do alcance das torres.
      "Inimigos no alcance da torre3" ~: [inimigo1, inimigo2] ~=? inimigosNoAlcance torre3 [inimigo1, inimigo2],
      "Inimigos no alcance da torre2" ~: [inimigo2] ~=? inimigosNoAlcance torre2 [inimigo1, inimigo2],

      -- | Teste: Atingir inimigos
      -- Verifica o efeito do ataque das torres nos inimigos.
      "Inimigo atingido por torre3" ~: inimigo1 { vidaInimigo = 80 } ~=? atingeInimigo torre3 inimigo1,
      "Inimigo atingido por torre2" ~: inimigo2 { vidaInimigo = 35 } ~=? atingeInimigo torre2 inimigo2,

      -- | Teste: Remoção de tipos de projéteis
      -- Verifica se projéteis de tipos específicos são corretamente removidos.
      "Remove projéteis do tipo Fogo" ~: [projGelo] ~=? removeTipo Fogo [projFogo, projGelo],
      "Remove projéteis do tipo Gelo" ~: [projFogo] ~=? removeTipo Gelo [projFogo, projGelo],

      -- | Testes para a função 'existe'
      -- Verifica se projéteis de um tipo específico estão presentes na lista.
      "Existe projétil do tipo Fogo" ~: True ~=? existe Fogo [projFogo, projGelo],
      "Não existe projétil do tipo Resina" ~: False ~=? existe Resina [projFogo, projGelo],

      -- | Testes para a função 'dobraDuracao'
      -- Verifica se a duração dos projéteis de um tipo específico é dobrada.
      "Dobra a duração do projétil Fogo" ~: [projFogo { duracaoProjetil = Finita 10 }, projGelo] ~=? dobraDuracao Fogo [projFogo, projGelo],
      "Dobra a duração do projétil Gelo" ~: [projFogo, projGelo { duracaoProjetil = Finita 6 }] ~=? dobraDuracao Gelo [projFogo, projGelo],

      -- | Testes para a função 'combinaDuracaoProjetil'
      -- Verifica se a duração dos projéteis do mesmo tipo é combinada.
      "Combina duração dos projéteis do mesmo tipo" ~: [Projetil Fogo (Finita 8), projGelo] ~=? combinaDuracaoProjetil Fogo [projFogo, projFogo { duracaoProjetil = Finita 3 }, projGelo],
      "Combina duração com apenas um projétil" ~: [projFogo] ~=? combinaDuracaoProjetil Fogo [projFogo],

      -- | Testes para a função 'atualizaSinergia'
      -- Verifica as regras de sinergia entre projéteis.
      "Regra i: Remove Fogo e Gelo" ~: [] ~=? atualizaSinergia projFogo [projFogo, projGelo],
      "Regra ii: Remove Resina e dobra Fogo" ~: [projFogo { duracaoProjetil = Finita 10 }] ~=? atualizaSinergia projFogo [projFogo, projResina],

      -- | Testes para a função 'terminouJogo'
      -- Verifica se o jogo termina corretamente com vitória, derrota ou ainda em progresso.
      "Jogo terminou com vitória" ~: True ~=? terminouJogo jogoVitoria,
      "Jogo terminou com derrota" ~: True ~=? terminouJogo jogoDerrota,
      "Jogo ainda em progresso" ~: False ~=? terminouJogo jogoContinua,

      -- | Testes para a função 'ganhouJogo'
      -- Verifica se o jogador ganhou o jogo.
      "Jogador ganhou o jogo" ~: True ~=? ganhouJogo jogoVitoria,
      "Jogador não ganhou o jogo (continua)" ~: False ~=? ganhouJogo jogoContinua,
      "Jogador não ganhou o jogo (derrota)" ~: False ~=? ganhouJogo jogoDerrota,

      -- | Testes para a função 'perdeuJogo'
      -- Verifica se o jogador perdeu o jogo.
      "Jogador perdeu o jogo" ~: True ~=? perdeuJogo jogoDerrota,
      "Jogador não perdeu o jogo (continua)" ~: False ~=? perdeuJogo jogoContinua,
      "Jogador não perdeu o jogo (vitória)" ~: False ~=? perdeuJogo jogoVitoria

         ]
