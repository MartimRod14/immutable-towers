module Tarefa1Spec (testesTarefa1) where

import Test.HUnit
import LI12425
import Tarefa1 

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

torreRelva :: Torre
torreRelva = Torre {posicaoTorre = (0.5, 1.5), danoTorre = 10, alcanceTorre = 1, rajadaTorre = 1, cicloTorre = 1, tempoTorre = 0, projetilTorre = Projetil Fogo (Finita 5)}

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


-- Outra torre válida, em relva e não sobreposta
torre2 :: Torre
torre2 = Torre {posicaoTorre = (0.5, 0.5), danoTorre = 15, alcanceTorre = 2, rajadaTorre = 2, cicloTorre = 2, tempoTorre = 0, projetilTorre = Projetil Gelo (Finita 3)}

-- Torre fora de terreno de relva
torreForaDeRelva :: Torre
torreForaDeRelva = Torre {posicaoTorre = (1.5, 0.5), danoTorre = 10, alcanceTorre = 1, rajadaTorre = 1, cicloTorre = 1, tempoTorre = 0, projetilTorre = Projetil Fogo (Finita 5)}

-- Torre com alcance zero
torreAlcanceZero :: Torre
torreAlcanceZero = Torre {posicaoTorre = (1.5, 1.5), danoTorre = 10, alcanceTorre = 0, rajadaTorre = 1, cicloTorre = 1, tempoTorre = 0, projetilTorre = Projetil Fogo (Finita 5)}

-- Torre com rajada zero
torreRajadaZero :: Torre
torreRajadaZero = Torre {posicaoTorre = (1.5, 1.5), danoTorre = 10, alcanceTorre = 1, rajadaTorre = 0, cicloTorre = 1, tempoTorre = 0, projetilTorre = Projetil Fogo (Finita 5)}

-- Torre com ciclo negativo
torreCicloNegativo :: Torre
torreCicloNegativo = Torre {posicaoTorre = (1.5, 1.5), danoTorre = 10, alcanceTorre = 1, rajadaTorre = 1, cicloTorre = -1, tempoTorre = 0, projetilTorre = Projetil Fogo (Finita 5)}

-- Torres sobrepostas
torresSobrepostas :: [Torre]
torresSobrepostas =
  [ Torre {posicaoTorre = (1.5, 1.5), danoTorre = 10, alcanceTorre = 1, rajadaTorre = 1, cicloTorre = 1, tempoTorre = 0, projetilTorre = Projetil Fogo (Finita 5)},
    Torre {posicaoTorre = (1.5, 1.5), danoTorre = 15, alcanceTorre = 2, rajadaTorre = 2, cicloTorre = 2, tempoTorre = 0, projetilTorre = Projetil Gelo (Finita 3)}
  ]

-- Exemplos de jogos
jogoValido :: Jogo
jogoValido = Jogo
  { mapaJogo = mapaValido,
    baseJogo = baseValida,
    torresJogo = [torreRelva],
    portaisJogo = [portal1],
    inimigosJogo = [inimigoValido1],
    lojaJogo = []
  }

jogoInvalidoMapa :: Jogo
jogoInvalidoMapa = Jogo
  { mapaJogo = mapaInvalido, -- Mapa com problemas
    baseJogo = baseValida,
    torresJogo = [torreRelva],
    portaisJogo = [portal1],
    inimigosJogo = [inimigoValido1],
    lojaJogo = []
  }

jogoInvalidoBase :: Jogo
jogoInvalidoBase = Jogo
  { mapaJogo = mapaValido,
    baseJogo = baseInvalida, -- Base sobreposta ao portal
    torresJogo = [torreRelva],
    portaisJogo = [portal1],
    inimigosJogo = [inimigoValido1],
    lojaJogo = []
  }

jogoInvalidoTorres :: Jogo
jogoInvalidoTorres = Jogo
  { mapaJogo = mapaValido,
    baseJogo = baseValida,
    torresJogo = [torreSobrePortal], -- Torre sobreposta ao portal
    portaisJogo = [portal1],
    inimigosJogo = [inimigoValido1],
    lojaJogo = []
  }



-- Testes para validaJogo
testesValidaJogo :: Test
testesValidaJogo =
  TestLabel "Testes Valida Jogo" $
    test
      [ "Jogo válido" ~: True ~=? validaJogo jogoValido,
        "Jogo inválido por mapa" ~: False ~=? validaJogo jogoInvalidoMapa,
        "Jogo inválido por base" ~: False ~=? validaJogo jogoInvalidoBase,
        "Jogo inválido por torres" ~: False ~=? validaJogo jogoInvalidoTorres,
        "Jogo inválido por inimigos" ~:
            let jogoInvalidoInimigos = Jogo
                  { mapaJogo = mapaValido, -- Mapa válido
                    baseJogo = baseValida, -- Base válida
                    torresJogo = [torreRelva], -- Torre válida
                    portaisJogo = [portal1], -- Portal válido
                    inimigosJogo = [inimigoForaDeTerra { posicaoInimigo = (0.5, 1.5) }], -- Posição inválida
                    lojaJogo = [] -- Loja vazia
                  }
            in False ~=? validaJogo jogoInvalidoInimigos
      ]




-- | Suite de testes da Tarefa 1
-- Verifica a validade de portais, inimigos, torres e base, assim como o mapa do jogo.
testesTarefa1 :: Test
testesTarefa1 =
  TestLabel "Testes Tarefa 1" $
    test
      [ -- | Testes para a validação de portais
        -- Verifica se os portais são válidos com base na sua posição e ligação à base.
        "Portal sobre terra válido" ~: True ~=? validaPortais mapaValido (posicaoBase baseValida) [torre1] [portal1],
        "Portal não sobre terra" ~: False ~=? validaPortais mapaInvalido (posicaoBase baseValida) [torre1] [portalInvalido],
        "Portal ligado à base" ~: True ~=? validaPortais mapaValido (posicaoBase baseValida) [torre1] [portal1],
        "Portal não ligado à base" ~: False ~=? validaPortais mapaInvalido (posicaoBase baseValida) [torre1] [portal2],
        "Portal sobreposto à base" ~: False ~=? validaPortais mapaValido (posicaoBase baseInvalida) [torre1] [portal1],
        "Portal sobreposto à torre" ~: False ~=? validaPortais mapaValido (posicaoBase baseValida) [torreSobrePortal] [portal1],

        -- | Testes para a validação de inimigos
        -- Verifica a posição, velocidade e os projéteis associados aos inimigos.
        "Inimigo por lançar válido" ~: True ~=? validaInimigosPorLancar (0.5, 0.5) [inimigoValido1],
        "Inimigo por lançar inválido (posição diferente do portal)" ~: False ~=? validaInimigosPorLancar (1.5, 0.5) [inimigoValido1],
        "Inimigo válido sobre terra" ~: True ~=? validaInimigosSobreTerra mapaValido [inimigoValido1],
        "Inimigo fora de terra" ~: False ~=? validaInimigosSobreTerra mapaInvalido [inimigoForaDeTerra],
        "Inimigo com velocidade positiva" ~: True ~=? validaVelocidadeInimigos [inimigoValido1],
        "Inimigo com velocidade negativa" ~: False ~=? validaVelocidadeInimigos [inimigoVelocidadeNegativa],
        "Inimigo com projéteis válidos" ~: True ~=? validaProjeteisInimigo [inimigoValido2],
        "Inimigo com projéteis duplicados" ~: False ~=? validaProjeteisInimigo [inimigoComProjeteisDuplicados],
        "Inimigo com projéteis inválidos (Fogo e Resina)" ~: False ~=? validaProjeteisInimigo [inimigoComFogoEResina],

        -- | Testes para a validação de torres
        -- Verifica a posição, alcance, rajada, ciclo e sobreposição das torres no mapa.
        "Torres sobre relva válidas" ~: True ~=? validaTorresSobreRelva mapaValido [torreRelva],
        "Torre fora de relva" ~: False ~=? validaTorresSobreRelva mapaValido [torreForaDeRelva],
        "Torre com alcance positivo" ~: True ~=? validaAlcanceTorres [torre1],
        "Torre com alcance zero" ~: False ~=? validaAlcanceTorres [torreAlcanceZero],
        "Torre com rajada positiva" ~: True ~=? validaRajadaTorres [torre1],
        "Torre com rajada zero" ~: False ~=? validaRajadaTorres [torreRajadaZero],
        "Torre com ciclo não negativo" ~: True ~=? validaCicloTorres [torre1],
        "Torre com ciclo negativo" ~: False ~=? validaCicloTorres [torreCicloNegativo],
        "Torres não sobrepostas" ~: True ~=? validaSobreposicaoTorres [torre1, torre2],
        "Torres sobrepostas" ~: False ~=? validaSobreposicaoTorres torresSobrepostas,
        "Torres válidas no mapa" ~: True ~=? validaTorres mapaValido [torreRelva],
        "Torres inválidas no mapa (uma fora de relva)" ~: False ~=? validaTorres mapaValido [torre1, torreForaDeRelva],

        -- | Testes para a validação da base
        -- Verifica se a base está corretamente posicionada e configurada.
        "Base sobre Terra válida" ~: True ~=? validaBaseSobreTerra mapaValido baseValida,
        "Base sobre Água inválida" ~: False ~=? validaBaseSobreTerra mapaInvalido baseValida,
        "Base com créditos válidos" ~: True ~=? validaBaseCredito baseValida,
        "Base com crédito negativo" ~: False ~=? validaBaseCredito baseInvalida { creditosBase = -10 },
        "Base não sobreposta a torre ou portal" ~: True ~=? validaSobreposicaoBase baseValida [torre1] [portal1],
        "Base sobreposta a torre" ~: False ~=? validaSobreposicaoBase baseValida [torre1 { posicaoTorre = posicaoBase baseValida }] [portal1],
        "Base sobreposta a portal" ~: False ~=? validaSobreposicaoBase baseValida [torre1] [portal1 { posicaoPortal = posicaoBase baseValida }],
        "Base válida no mapa" ~: True ~=? validaBase mapaValido baseValida [torre1] [portal1],
        "Base inválida por estar sobre Água" ~: False ~=? validaBase mapaInvalido baseValida [torre1] [portal1],
        "Base inválida por crédito negativo" ~: False ~=? validaBase mapaValido baseInvalida { creditosBase = -10 } [torre1] [portal1],
        "Base inválida por sobreposição com torre" ~: False ~=? validaBase mapaValido baseValida [torre1 { posicaoTorre = posicaoBase baseValida }] [portal1],
        "Base inválida por sobreposição com portal" ~: False ~=? validaBase mapaValido baseValida [torre1] [portal1 { posicaoPortal = posicaoBase baseValida }],

        -- | Testes gerais para a validação do jogo
        -- Verifica se o estado do jogo é válido como um todo.
        testesValidaJogo
      ]


