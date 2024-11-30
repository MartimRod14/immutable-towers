module Tarefa1Spec (testesTarefa1) where

import Test.HUnit
import LI12425
import Tarefa1 (validaPortais, validaInimigosPorLancar, validaInimigosSobreTerra, validaVelocidadeInimigos, validaProjeteisInimigo)

-- Exemplos de mapas
mapaValido :: Mapa
mapaValido =
  [ [Terra, Terra],
    [Relva, Terra]
  ]

mapaInvalido :: Mapa
mapaInvalido =
  [ [Relva, Relva],
    [Relva, Agua]
  ]

-- Exemplos de portais
portal1 :: Portal
portal1 = Portal {posicaoPortal = (0.5, 0.5), ondasPortal = []}

portal2 :: Portal
portal2 = Portal {posicaoPortal = (1.5, 0.5), ondasPortal = []}

portalInvalido :: Portal
portalInvalido = Portal {posicaoPortal = (0.5, 1.5), ondasPortal = []} -- Fora de Terra

-- Exemplos de base
baseValida :: Base
baseValida = Base {vidaBase = 100, posicaoBase = (1.5, 0.5), creditosBase = 50}

baseInvalida :: Base
baseInvalida = Base {vidaBase = 100, posicaoBase = (0.5, 0.5), creditosBase = 50} -- Sobreposta ao portal

-- Exemplos de torres
torre1 :: Torre
torre1 = Torre {posicaoTorre = (1.5, 1.5), danoTorre = 10, alcanceTorre = 1, rajadaTorre = 1, cicloTorre = 1, tempoTorre = 0, projetilTorre = Projetil Fogo (Finita 5)}

torreSobrePortal :: Torre
torreSobrePortal = Torre {posicaoTorre = (0.5, 0.5), danoTorre = 10, alcanceTorre = 1, rajadaTorre = 1, cicloTorre = 1, tempoTorre = 0, projetilTorre = Projetil Gelo (Finita 3)}

-- Exemplos de inimigos
inimigoValido1 :: Inimigo
inimigoValido1 = Inimigo (0.5, 0.5) Norte 10 1 1 5 []

inimigoValido2 :: Inimigo
inimigoValido2 = Inimigo (1.5, 0.5) Este 15 2 2 10 [Projetil Gelo (Finita 3)]

inimigoComProjeteisDuplicados :: Inimigo
inimigoComProjeteisDuplicados = Inimigo (0.5, 0.5) Norte 10 1 1 5 [Projetil Fogo (Finita 5), Projetil Fogo (Finita 3)]

inimigoComFogoEResina :: Inimigo
inimigoComFogoEResina = Inimigo (0.5, 0.5) Norte 10 1 1 5 [Projetil Fogo (Finita 5), Projetil Resina (Finita 3)]

inimigoForaDeTerra :: Inimigo
inimigoForaDeTerra = Inimigo (1.5, 1.5) Sul 10 1 1 5 []

inimigoVelocidadeNegativa :: Inimigo
inimigoVelocidadeNegativa = Inimigo (0.5, 0.5) Norte 10 (-1) 1 5 []

-- Suite de testes
testesTarefa1 :: Test
testesTarefa1 =
  TestLabel "Testes Tarefa 1" $
    test
      [ -- Testes para portais
        "Portal sobre terra válido" ~: True ~=? validaPortais mapaValido (posicaoBase baseValida) [torre1] [portal1],
        "Portal não sobre terra" ~: False ~=? validaPortais mapaInvalido (posicaoBase baseValida) [torre1] [portalInvalido],
        "Portal ligado à base" ~: True ~=? validaPortais mapaValido (posicaoBase baseValida) [torre1] [portal1],
        "Portal não ligado à base" ~: False ~=? validaPortais mapaInvalido (posicaoBase baseValida) [torre1] [portal2],
        "Portal sobreposto à base" ~: False ~=? validaPortais mapaValido (posicaoBase baseInvalida) [torre1] [portal1],
        "Portal sobreposto à torre" ~: False ~=? validaPortais mapaValido (posicaoBase baseValida) [torreSobrePortal] [portal1],

        -- Testes para inimigos
        "Inimigo por lançar válido" ~: True ~=? validaInimigosPorLancar (0.5, 0.5) [inimigoValido1],
        "Inimigo por lançar inválido (posição diferente do portal)" ~: False ~=? validaInimigosPorLancar (1.5, 0.5) [inimigoValido1],
        "Inimigo válido sobre terra" ~: True ~=? validaInimigosSobreTerra mapaValido [inimigoValido1],
        "Inimigo fora de terra" ~: False ~=? validaInimigosSobreTerra mapaInvalido [inimigoForaDeTerra],
        "Inimigo com velocidade positiva" ~: True ~=? validaVelocidadeInimigos [inimigoValido1],
        "Inimigo com velocidade negativa" ~: False ~=? validaVelocidadeInimigos [inimigoVelocidadeNegativa],
        "Inimigo com projéteis válidos" ~: True ~=? validaProjeteisInimigo [inimigoValido2],
        "Inimigo com projéteis duplicados" ~: False ~=? validaProjeteisInimigo [inimigoComProjeteisDuplicados],
        "Inimigo com projéteis inválidos (Fogo e Resina)" ~: False ~=? validaProjeteisInimigo [inimigoComFogoEResina]
      ]
