module Tarefa2Spec (testesTarefa2) where

import Test.HUnit
import LI12425
import Tarefa2


-- Exemplos de posições
posicao1, posicao2, posicao3 :: Posicao
posicao1 = (0.0, 0.0)
posicao2 = (3.0, 4.0) -- Distância de 5.0 em relação a (0.0, 0.0)
posicao3 = (1.0, 1.0) -- Distância de ~1.41 em relação a (0.0, 0.0)

-- Exemplos de projéteis
projFogo, projGelo, projResina :: Projetil
projFogo = Projetil Fogo (Finita 5)
projGelo = Projetil Gelo (Finita 3)
projResina = Projetil Resina (Finita 2)

-- Exemplos de inimigos
inimigo1, inimigo2 :: Inimigo
inimigo1 = Inimigo posicao2 Norte 100 1 10 5 [projFogo]
inimigo2 = Inimigo posicao3 Este 50 2 5 10 [projGelo]

-- Exemplos de torres
torre3, torre2 :: Torre
torre3 = Torre { posicaoTorre = posicao1, danoTorre = 20, alcanceTorre = 5, rajadaTorre = 1, cicloTorre = 1, tempoTorre = 0, projetilTorre = projFogo }
torre2 = Torre { posicaoTorre = posicao1, danoTorre = 15, alcanceTorre = 2, rajadaTorre = 1, cicloTorre = 1, tempoTorre = 0, projetilTorre = projGelo }


-- Testes
testesTarefa2 :: Test
testesTarefa2 = TestLabel "Testes Tarefa 2" $
  test
    [ -- Testes para distancia
      "Distância entre (0,0) e (3,4)" ~: 5.0 ~=? distancia posicao1 posicao2,
      "Distância entre (0,0) e (1,1)" ~: sqrt 2 ~=? distancia posicao1 posicao3,

      -- Testes para inimigosNoAlcance
      "Inimigos no alcance da torre3" ~: [inimigo1, inimigo2] ~=? inimigosNoAlcance torre3 [inimigo1, inimigo2],
      "Inimigos no alcance da torre2" ~: [inimigo2] ~=? inimigosNoAlcance torre2 [inimigo1, inimigo2],

      -- Testes para atingeInimigo
      "Inimigo atingido por torre3" ~: inimigo1 { vidaInimigo = 80 } ~=? atingeInimigo torre3 inimigo1,
      "Inimigo atingido por torre2" ~: inimigo2 { vidaInimigo = 35 } ~=? atingeInimigo torre2 inimigo2,

      -- Testes para removeTipo
      "Remove projéteis do tipo Fogo" ~: [projGelo] ~=? removeTipo Fogo [projFogo, projGelo],
      "Remove projéteis do tipo Gelo" ~: [projFogo] ~=? removeTipo Gelo [projFogo, projGelo],

      -- Testes para existe
      "Existe projétil do tipo Fogo" ~: True ~=? existe Fogo [projFogo, projGelo],
      "Não existe projétil do tipo Resina" ~: False ~=? existe Resina [projFogo, projGelo],

      -- Testes para dobraDuracao
      "Dobra a duração do projétil Fogo" ~: [projFogo { duracaoProjetil = Finita 10 }, projGelo] ~=? dobraDuracao Fogo [projFogo, projGelo],
      "Dobra a duração do projétil Gelo" ~: [projFogo, projGelo { duracaoProjetil = Finita 6 }] ~=? dobraDuracao Gelo [projFogo, projGelo],

      -- Testes para combinaDuracaoProjetil
      "Combina duração dos projéteis do mesmo tipo" ~: [Projetil Fogo (Finita 8), projGelo] ~=? combinaDuracaoProjetil Fogo [projFogo, projFogo { duracaoProjetil = Finita 3 }, projGelo],
      "Combina duração com apenas um projétil" ~: [projFogo] ~=? combinaDuracaoProjetil Fogo [projFogo],

      -- Testes para atualizaSinergia
      "Regra i: Remove Fogo e Gelo" ~: [] ~=? atualizaSinergia projFogo [projFogo, projGelo],
      "Regra ii: Remove Resina e dobra Fogo" ~: [projFogo { duracaoProjetil = Finita 10 }] ~=? atualizaSinergia projFogo [projFogo, projResina]
      -- (por resolver) "Regra iii/iv: Adiciona novo projétil" ~: sortBy comparaProjetil [projFogo, projGelo] ~=? sortBy comparaProjetil (atualizaSinergia projGelo [projFogo])
    ]
