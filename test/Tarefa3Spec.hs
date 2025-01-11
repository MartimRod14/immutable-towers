module Tarefa3Spec (testesTarefa3) where


import Test.HUnit
import LI12425
import Tarefa3

-- Torres de teste
torreA, torreB, torreC :: Torre
torreA = Torre { posicaoTorre = (0, 0), danoTorre = 10, alcanceTorre = 5, rajadaTorre = 1, cicloTorre = 3, tempoTorre = 0, projetilTorre = Projetil Fogo (Finita 3) }
torreB = Torre { posicaoTorre = (1, 1), danoTorre = 15, alcanceTorre = 3, rajadaTorre = 2, cicloTorre = 4, tempoTorre = 1, projetilTorre = Projetil Gelo (Finita 5) }
torreC = Torre { posicaoTorre = (2, 2), danoTorre = 20, alcanceTorre = 7, rajadaTorre = 1, cicloTorre = 2, tempoTorre = 0, projetilTorre = Projetil Resina (Finita 4) }

-- Inimigos de teste
inimigoA, inimigoB, inimigoD :: Inimigo
inimigoA = Inimigo { posicaoInimigo = (3.0, 4.0), direcaoInimigo = Norte, vidaInimigo = 100, velocidadeInimigo = 1.0, ataqueInimigo = 10, butimInimigo = 5, projeteisInimigo = [] }
inimigoB = Inimigo { posicaoInimigo = (5.0, 6.0), direcaoInimigo = Este, vidaInimigo = 80, velocidadeInimigo = 1.5, ataqueInimigo = 15, butimInimigo = 10, projeteisInimigo = [] }
inimigoD = Inimigo { posicaoInimigo = (7.0, 8.0), direcaoInimigo = Sul, vidaInimigo = 120, velocidadeInimigo = 0.8, ataqueInimigo = 20, butimInimigo = 15, projeteisInimigo = [] }

inimigoC :: Inimigo
inimigoC = Inimigo
  { posicaoInimigo = (2.0, 2.0)
  , direcaoInimigo = Sul
  , vidaInimigo = 50
  , velocidadeInimigo = 1.2
  , ataqueInimigo = 10
  , butimInimigo = 15
  , projeteisInimigo = [Projetil Gelo (Finita 3)]
  }

-- Exemplos de Portais e Ondas
--ondaA, ondaB :: Onda
--ondaA = Onda [inimigoA, inimigoB] 3 1 0
--ondaB = Onda [inimigoC] 2 2 1

-- Portais de teste
portalA, portalB :: Portal
portalA = Portal { posicaoPortal = (0.5, 0.5), ondasPortal = [] }
portalB = Portal { posicaoPortal = (1.5, 1.5), ondasPortal = [] }

-- Base do Jogo
baseTeste :: Base
baseTeste = Base { vidaBase = 100, creditosBase = 50, posicaoBase = (10,10) }


-- Mapa de teste
mapaTeste :: Mapa
mapaTeste = [[Relva, Relva, Relva], [Relva, Relva, Relva], [Relva, Relva, Relva]]

lojaTeste :: Loja
lojaTeste = [(20, torreA), (30, torreB)]

-- Jogo inicial
jogoInicial :: Jogo
jogoInicial = Jogo
  { mapaJogo = mapaTeste
  , torresJogo = [torreA, torreB, torreC]
  , inimigosJogo = [inimigoA, inimigoB, inimigoD]
  , portaisJogo = [portalA, portalB]
  , baseJogo = baseTeste
  , lojaJogo = lojaTeste
  }


-- Ondas e portais para os testes
ondaAtiva = Onda { inimigosOnda = [inimigoA], cicloOnda = 2.0, tempoOnda = 0.0, entradaOnda = 0.0 }
ondaNaoAtiva = Onda { inimigosOnda = [inimigoB], cicloOnda = 2.0, tempoOnda = 1.0, entradaOnda = 1.0 }

portalAtivo = Portal { posicaoPortal = (0.5, 0.5), ondasPortal = [ondaAtiva] }
portalInativo = Portal { posicaoPortal = (1.5, 1.5), ondasPortal = [ondaNaoAtiva] }

-- Definir o portal esperado
portalEsperado :: Portal
portalEsperado = Portal 
    { posicaoPortal = (1.5, 1.5)
    , ondasPortal = [Onda 
        { inimigosOnda = [Inimigo 
            { posicaoInimigo = (5.0, 6.0)
            , direcaoInimigo = Este
            , vidaInimigo = 80.0
            , velocidadeInimigo = 1.5
            , ataqueInimigo = 15.0
            , butimInimigo = 10
            , projeteisInimigo = []
            }]
        , cicloOnda = 2.0
        , tempoOnda = 2.0
        , entradaOnda = 1.0
        }]
    }

-- Definir os inimigos esperados
inimigosEsperados :: [Inimigo]
inimigosEsperados = 
    [ Inimigo 
        { posicaoInimigo = (3.0, 4.0)
        , direcaoInimigo = Norte
        , vidaInimigo = 100.0
        , velocidadeInimigo = 1.0
        , ataqueInimigo = 10.0
        , butimInimigo = 5
        , projeteisInimigo = []
        }
    , Inimigo 
        { posicaoInimigo = (5.0, 6.0)
        , direcaoInimigo = Este
        , vidaInimigo = 80.0
        , velocidadeInimigo = 1.5
        , ataqueInimigo = 15.0
        , butimInimigo = 10
        , projeteisInimigo = []
        }
    , Inimigo 
        { posicaoInimigo = (7.0, 8.0)
        , direcaoInimigo = Sul
        , vidaInimigo = 120.0
        , velocidadeInimigo = 0.8
        , ataqueInimigo = 20.0
        , butimInimigo = 15
        , projeteisInimigo = []
        }
    ]


-- Testes para a função atingeInimigo
{-|testAtingeInimigo :: Test
testAtingeInimigo =
  TestLabel "Testes Atinge Inimigo" $
    test
      [ "Inimigo perde vida ao ser atacado" ~:
          inimigoA { vidaInimigo = 90 } ~=? atingeInimigo torreA inimigoA,
        "Inimigo com vida 0 é eliminado" ~:
          True ~=? foiEliminado (atingeInimigo torreA inimigoA { vidaInimigo = 10 })
      ]
-}


testAtualizaJogo :: Test
testAtualizaJogo =
  TestLabel "Testes Atualiza Jogo" $
    test
      [ "Sem alterações com tempo 0" ~:
            let jogoEsperado = jogoInicial
                    { torresJogo = [torreA {tempoTorre = 0}, torreB {tempoTorre = 1}, torreC {tempoTorre = 0}],
                      inimigosJogo = [inimigoA {vidaInimigo = 100.0},
                                      inimigoB {vidaInimigo = 80.0},
                                      inimigoD {vidaInimigo = 120.0}]
                    }
            in jogoEsperado ~=? atualizaJogo 0 jogoInicial,
          

        "Atualizações com tempo 1" ~:
            let 
                -- Definição do jogo inicial
                jogoInicial = Jogo 
                    { torresJogo = [torreA, torreB, torreC],
                      inimigosJogo = [inimigoA, inimigoB, inimigoD],
                      baseJogo = Base { vidaBase = 100.0, creditosBase = 50, posicaoBase = (10.0, 10.0) },
                      portaisJogo = [Portal { posicaoPortal = (0.5, 0.5), ondasPortal = [] },
                                    Portal { posicaoPortal = (1.5, 1.5), ondasPortal = [] }],
                      mapaJogo = [[Relva, Relva, Relva], [Relva, Relva, Relva], [Relva, Relva, Relva]],
                      lojaJogo = []
                    }

                -- Definição do estado esperado
                jogoEsperado = jogoInicial
                    { torresJogo = [torreA {tempoTorre = 3.0}, 
                                    torreB {tempoTorre = 0.0}, 
                                    torreC {tempoTorre = 2.0}],
                      inimigosJogo = [inimigoA {posicaoInimigo = (3.0, 4.7), vidaInimigo = 69.0, 
                                                projeteisInimigo = [Projetil Resina (Finita 4.0), 
                                                                    Projetil Fogo (Finita 3.0)]},
                                      inimigoB {posicaoInimigo = (6.5, 6.0), vidaInimigo = 80.0},
                                      inimigoD {posicaoInimigo = (7.0, 7.2), vidaInimigo = 120.0}]
                    }

            in jogoEsperado ~=? atualizaJogo 1 jogoInicial
          ]


testAtualizaPortais :: Test
testAtualizaPortais =
  TestLabel "Testes Atualiza Portais" $
    test
      [ "Sem lançamento de inimigos (ciclo não atingido)" ~:
            let portalEsperado = portalInativo { ondasPortal = [ondaNaoAtiva { tempoOnda = 2.0, entradaOnda = 0.0, inimigosOnda = [] }] }
                inimigosEsperados = inimigosJogo jogoInicial ++ 
                                    [Inimigo { posicaoInimigo = (5.0,6.0), 
                                              direcaoInimigo = Este, 
                                              vidaInimigo = 80.0, 
                                              velocidadeInimigo = 1.5, 
                                              ataqueInimigo = 15.0, 
                                              butimInimigo = 10, 
                                              projeteisInimigo = [] }]
            in ([portalEsperado], inimigosEsperados) ~=? atualizaPortais 1 [portalInativo] (inimigosJogo jogoInicial),


        "Lança inimigos ativos de portalAtivo" ~:
            let portalEsperado = portalAtivo { ondasPortal = [ondaAtiva { inimigosOnda = [], tempoOnda = 2.0, entradaOnda = -1.0 }] }
                inimigosEsperados = [inimigoA]
            in ([portalEsperado], inimigosEsperados) ~=? atualizaPortais 1 [portalAtivo] []

      ]
  where
    jogoEsperado =
      jogoInicial
        { torresJogo = [torreA {tempoTorre = 1}, torreB {tempoTorre = 0}, torreC {tempoTorre = 3}],
          inimigosJogo = [inimigoA {vidaInimigo = 40}, inimigoB, inimigoD],
          baseJogo = baseTeste {creditosBase = 70} -- Butim de inimigoD somado
        }



-- Testes para aplicaMovimentoInimigo
testAplicaMovimentoInimigo :: Test
testAplicaMovimentoInimigo =
  TestLabel "Testes Aplica Movimento Inimigo" $
    test
      [ "Movimento sem efeitos" ~: inimigoA { posicaoInimigo = (3.0, 5.0) } 
            ~=? aplicaMovimentoInimigo 1 inimigoA,

        "Movimento impedido por Gelo"
          ~: inimigoC { posicaoInimigo = (2.0, 2.0) } -- Não se move devido ao efeito Gelo
          ~=? aplicaMovimentoInimigo 3 inimigoC

      ]

-- Testes para processaInimigos
{-testProcessaInimigos :: Test
testProcessaInimigos =
  TestLabel "Testes Processa Inimigos" $
    test
      [ "Elimina inimigos mortos e soma butim" ~: 
          ([inimigoB { vidaInimigo = 70.0 }], 0, 10) -- Ajuste conforme o dano contínuo
          ~=? processaInimigos [inimigoB, inimigoA] (0, 0),

        "Base atacada por inimigos vivos" ~:
          ([inimigoB { vidaInimigo = 80.0 }], 0, 0)
          ~=? processaInimigos [inimigoB] (0, 10)
      ]
-}

-- Testes para calculaNovaPosicao
testCalculaNovaPosicao :: Test
testCalculaNovaPosicao =
  TestLabel "Testes Calcula Nova Posição" $
    test
      [ "Movimento Norte" ~: (3.0, 4.0) ~=? calculaNovaPosicao (3.0, 3.0) Norte 1.0,
        "Movimento Sul" ~: (3.0, 2.0) ~=? calculaNovaPosicao (3.0, 3.0) Sul 1.0,
        "Movimento Este" ~: (4.0, 3.0) ~=? calculaNovaPosicao (3.0, 3.0) Este 1.0,
        "Movimento Oeste" ~: (2.0, 3.0) ~=? calculaNovaPosicao (3.0, 3.0) Oeste 1.0
      ]

testAplicaDanoContinuo :: Test
testAplicaDanoContinuo =
  TestLabel "Testes Aplica Dano Contínuo" $
    test
      [ "Dano de projétil de fogo" ~:
          97.0 ~=? aplicaDanoContinuo [Projetil Fogo (Finita 3)] 100.0 3,
        "Sem dano de projétil de gelo" ~:
          100.0 ~=? aplicaDanoContinuo [Projetil Gelo (Finita 3)] 100.0 1
      ]

--testProcessaInimigosBase :: Test
--testProcessaInimigosBase =
--    TestLabel "Inimigo atinge a base" $
 --       let inimigo = Inimigo { posicaoInimigo = (0.0, 0.0), direcaoInimigo = Norte, vidaInimigo = 50, velocidadeInimigo = 1.0, ataqueInimigo = 10, butimInimigo = 5, projeteisInimigo = [] }
   --         basePos = (0.0, 0.0)
     --   in processaInimigos [inimigo] basePos ~?= ([], 0, 10)

testAtualizaInimigosBase :: Test
testAtualizaInimigosBase =
    TestLabel "Base perde vida com inimigo" $
        let jogoInicial = Jogo 
                { inimigosJogo = [Inimigo { posicaoInimigo = (0.0, 0.0), direcaoInimigo = Norte, vidaInimigo = 50, velocidadeInimigo = 1.0, ataqueInimigo = 10, butimInimigo = 5, projeteisInimigo = [] }],
                  baseJogo = Base { vidaBase = 100, creditosBase = 0, posicaoBase = (0.0, 0.0) },
                  torresJogo = [],
                  portaisJogo = [],
                  mapaJogo = [],
                  lojaJogo = [] -- Campo adicionado
                }
            jogoEsperado = jogoInicial 
                { inimigosJogo = [], 
                  baseJogo = Base { vidaBase = 90, creditosBase = 0, posicaoBase = (0.0, 0.0) } 
                }
        in atualizaInimigos 1 jogoInicial ~?= jogoEsperado


-- Teste para verificar a lógica de `atualizaInimigos`
testAtualizaInimigos2 :: Test
testAtualizaInimigos2 =
    TestLabel "Teste de Atualiza Inimigos" $
        TestCase $ do
            -- Define um estado inicial da base
            let baseInicial = Base { vidaBase = 100, posicaoBase = (5, 5), creditosBase = 50 }
            -- Define inimigos
            let inimigoEliminado = Inimigo (3, 2) Sul 0 0.01 30 20 [] -- Eliminado
            let inimigoAtivo = Inimigo (4, 4) Norte 50 0.01 20 10 []  -- Ainda ativo
            let inimigos = [inimigoEliminado, inimigoAtivo]
            -- Define o estado inicial do jogo
            let jogoInicial = Jogo { baseJogo = baseInicial, inimigosJogo = inimigos, portaisJogo = [], torresJogo = [], mapaJogo = [], lojaJogo = [] }

            -- Aplica a função `atualizaInimigos`
            let jogoFinal = atualizaInimigos 1 jogoInicial

            -- Verifica os resultados
            assertEqual "Créditos devem aumentar corretamente" 70 (creditosBase (baseJogo jogoFinal))
            assertEqual "Inimigos restantes devem ser apenas os ativos" [inimigoAtivo] (inimigosJogo jogoFinal)


-- Suíte completa
testesTarefa3 :: Test
testesTarefa3 =
  TestLabel "Testes Tarefa 3" $
    test
      [ testAtualizaJogo,
        testAtualizaPortais,
        testAplicaMovimentoInimigo,
        --testProcessaInimigos,
        testCalculaNovaPosicao,
        testAplicaDanoContinuo,
     --   testProcessaInimigosBase,
        testAtualizaInimigosBase,
        testAtualizaInimigos2
      ]

-- para ver
-- testVidaInimigos :: Test
-- testVidaInimigos =
--  TestLabel "Testes de Vida dos Inimigos" $
  --  test
    --  [ "Inimigo perde vida ao ser atacado" ~:
      --    inimigoInicial { vidaInimigo = 90 } ~=? atingeInimigo torreExemplo inimigoInicial,
       -- "Inimigo com vida 0 é eliminado" ~:
        --  True ~=? foiEliminado (atingeInimigo torreExemplo inimigoInicial { vidaInimigo = 10 })
     -- ]
