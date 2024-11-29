
module Tarefa1Spec (testesTarefa1) where

import Test.HUnit
import LI12425
import Tarefa1 (validaPortais)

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

-- Suite de testes
testesTarefa1 :: Test
testesTarefa1 =
  TestLabel "Testes Tarefa 1" $
    test
      [ "Portal sobre terra válido" ~: True ~=? validaPortais mapaValido (posicaoBase baseValida) [torre1] [portal1],
        "Portal não sobre terra" ~: False ~=? validaPortais mapaInvalido (posicaoBase baseValida) [torre1] [portalInvalido],
        "Portal ligado à base" ~: True ~=? validaPortais mapaValido (posicaoBase baseValida) [torre1] [portal1],
        "Portal não ligado à base" ~: False ~=? validaPortais mapaInvalido (posicaoBase baseValida) [torre1] [portal2],
        "Portal sobreposto à base" ~: False ~=? validaPortais mapaValido (posicaoBase baseInvalida) [torre1] [portal1],
        "Portal sobreposto à torre" ~: False ~=? validaPortais mapaValido (posicaoBase baseValida) [torreSobrePortal] [portal1],
        "Portal com mais de uma onda ativa" ~: 
          let portalComOndas = Portal {posicaoPortal = (0.5, 0.5), ondasPortal = [Onda [] 1 0 0, Onda [] 1 0 (-1)]}
          in False ~=? validaPortais mapaValido (posicaoBase baseValida) [torre1] [portalComOndas]
      ]