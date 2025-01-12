  module ImmutableTowers (
      ImmutableTowers(..),
      EstadoJogo(..),
      exemploMapa,
      lojaInicial,
      jogoInicial
  ) where


  import LI12425
  import Graphics.Gloss (Picture)

  data EstadoJogo = Menu | JogoAtivo | Fim Bool 
      deriving (Eq, Show)

  data ImmutableTowers = ImmutableTowers
    { estadoJogo :: EstadoJogo 
    , jogoAtual :: Jogo   
    , mapa :: Mapa
    , imagensCarregadas :: [(String,Picture)]
    , creditos :: Int 
    , loja :: Loja
    , basePosition :: (Int,Int)
    , torres :: [Torre]
    , torreEmPosicionamento :: Maybe Torre
    , portais :: [(Float,Float)]
    
    }

  exemploMapa :: Mapa
  exemploMapa =
    [ [Relva, Relva, Terra, Relva, Relva, Agua],
      [Relva, Relva, Terra, Relva, Relva, Relva],
      [Agua, Relva, Terra, Relva, Relva, Relva],
      [Agua, Relva, Terra, Terra, Relva, Relva],
      [Agua, Relva, Relva, Terra, Terra, Terra],
      [Relva, Relva,Relva,Relva,Relva,Relva]
    ]

  --torreExemplo :: Torre
  --torreExemplo = Torre { posicaoTorre = (0, 0), danoTorre = 10, alcanceTorre = 2, rajadaTorre = 1, cicloTorre = 2, tempoTorre = 0, projetilTorre = Projetil { tipoProjetil = Fogo, duracaoProjetil = Finita 2 } }

  lojaInicial :: Loja
  lojaInicial =
    [ (50, Torre { posicaoTorre = (0, 0),
                    danoTorre = 10,
                    alcanceTorre = 2,
                    rajadaTorre = 1, -- n maximo inimgos ao mm tempo
                    cicloTorre = 1, -- ciclo de tempo entre rajadas
                    tempoTorre = 2, -- tempo restante para prox rajada 
                    projetilTorre = Projetil { tipoProjetil = Fogo, duracaoProjetil = Finita 0.1 } }),
      (100, Torre { posicaoTorre = (0, 0),
                    danoTorre = 20,
                    alcanceTorre = 3,
                    rajadaTorre = 2,
                    cicloTorre = 6.0,
                    tempoTorre = 0,
                    projetilTorre = Projetil { tipoProjetil = Gelo, duracaoProjetil = Finita 4.0 } })
    ]


  jogoInicial :: Jogo
  jogoInicial = Jogo
    { baseJogo = Base { vidaBase = 100, posicaoBase = (4, 5), creditosBase = 200 },
      portaisJogo =
        [ Portal
            { posicaoPortal = (2, 1),
              ondasPortal =
                [ Onda
                    { inimigosOnda =
                        [ Inimigo 
                        (2, 1) 
                        Sul -- direcao
                        50 -- vida inimigo
                        0.01 -- velocidade 
                        100 -- dano causado
                        10 -- butim
                        [], -- Primeiro bárbaro
                        Inimigo (2, 1) Sul 50 0.01 30 10 [] -- Segundo bárbaro, com entradaOnda ajustada
                        ],
                      cicloOnda = 3, -- Intervalo de 2 segundos entre bárbaros
                      tempoOnda = 5, -- Tempo restante até a onda começar
                      entradaOnda = 5 -- Primeiro bárbaro entra após 1 segundo
                    },
                    Onda
                    { inimigosOnda =
                        [ Inimigo (2, 1) Sul 50 0.01 30 10 [] -- Segundo bárbaro
                        ],
                      cicloOnda = 2,
                      tempoOnda = 1,
                      entradaOnda = 2 -- Segundo bárbaro entra após 2 segundos
                    }
                ]
            }
        ],
      torresJogo = [],
      mapaJogo = exemploMapa,
      inimigosJogo = [], -- Lista inicial de inimigos
      lojaJogo = lojaInicial
    }


