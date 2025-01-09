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
                  rajadaTorre = 1,
                  cicloTorre = 2,
                  tempoTorre = 0,
                  projetilTorre = Projetil { tipoProjetil = Fogo, duracaoProjetil = Finita 2 } }),
    (100, Torre { posicaoTorre = (0, 0),
                  danoTorre = 20,
                  alcanceTorre = 3,
                  rajadaTorre = 2,
                  cicloTorre = 3,
                  tempoTorre = 0,
                  projetilTorre = Projetil { tipoProjetil = Gelo, duracaoProjetil = Finita 3 } })
  ]

jogoInicial :: Jogo
jogoInicial = Jogo
  { baseJogo = Base { vidaBase = 100, posicaoBase = (4, 5), creditosBase = 100 },
    portaisJogo =
      [ Portal
          { posicaoPortal = (2, 1),
            ondasPortal =
              [ Onda
                  { inimigosOnda =
                      [ Inimigo (2, 1) Sul 50 0.01 30 10 [], -- Primeiro bárbaro
                        Inimigo (2, 1) Sul 50 0.01 30 10 [] -- Segundo bárbaro, com entradaOnda ajustada
                      ],
                    cicloOnda = 2, -- Intervalo de 2 segundos entre bárbaros
                    tempoOnda = 1, -- Tempo restante até a onda começar
                    entradaOnda = 1 -- Primeiro bárbaro entra após 1 segundo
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



iniciaOndaInimigos :: [(Float,Float)] -> [Posicao]
iniciaOndaInimigos portais = map (\(x,y) -> (x,y)) portais

