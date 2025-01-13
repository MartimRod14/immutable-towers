 module ImmutableTowers where


import LI12425
import Graphics.Gloss (Picture)

data EstadoJogo = Menu | JogoAtivo | Pausa | Fim Bool 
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
  [ [Relva, Relva, Terra, Relva, Relva, Relva, Relva, Agua, Relva],
    [Relva, Relva, Terra, Relva, Relva, Relva, Relva, Agua, Relva],
    [Relva, Relva, Terra, Terra, Terra, Relva, Relva, Agua, Agua],
    [Relva, Relva, Relva, Relva, Terra, Relva, Relva, Relva, Relva],
    [Relva, Relva, Relva, Relva, Terra, Terra, Terra, Relva, Relva],
    [Relva, Relva, Relva, Relva, Relva, Relva, Terra, Relva, Relva],
    [Agua, Agua, Relva, Relva, Relva, Relva, Terra, Relva, Relva],
    [Relva, Agua, Agua, Relva, Relva, Relva, Terra, Relva, Relva],
    [Relva, Relva, Agua, Relva, Relva, Relva, Terra, Terra, Terra]
  ]


--torreExemplo :: Torre
--torreExemplo = Torre { posicaoTorre = (0, 0), danoTorre = 10, alcanceTorre = 2, rajadaTorre = 1, cicloTorre = 2, tempoTorre = 0, projetilTorre = Projetil { tipoProjetil = Fogo, duracaoProjetil = Finita 2 } }

 
lojaInicial :: Loja
lojaInicial =
  [ (50, Torre { posicaoTorre = (0, 0),
                 danoTorre = 10,
                 alcanceTorre = 3,
                 rajadaTorre = 1,
                 cicloTorre = 5,  
                 tempoTorre = 0,
                 projetilTorre = Projetil { tipoProjetil = Fogo, duracaoProjetil = Finita 5 } }),
    (100, Torre { posicaoTorre = (0, 0),
                  danoTorre = 1,
                  alcanceTorre = 3,
                  rajadaTorre = 1,
                  cicloTorre = 10,
                  tempoTorre = 0,
                  projetilTorre = Projetil { tipoProjetil = Gelo, duracaoProjetil = Finita 5 } }),
    (150, Torre { posicaoTorre = (0, 0),
                  danoTorre = 1,
                  alcanceTorre = 3,
                  rajadaTorre = 2,
                  cicloTorre = 10,
                  tempoTorre = 0,
                  projetilTorre = Projetil { tipoProjetil = Resina, duracaoProjetil = Finita 10.0 } })
  ]


jogoInicial :: Jogo
jogoInicial = Jogo
  { baseJogo = Base { vidaBase = 100, posicaoBase = (8, 8), creditosBase = 200 },
     portaisJogo =
      [ Portal
          { posicaoPortal = (2, 1),
            ondasPortal =
              [ Onda
                  { inimigosOnda = [ Inimigo (2,1) Sul 50 0.01 100 10 []],
                    cicloOnda = 3, -- Intervalo de 2 segundos entre bárbaros
                    tempoOnda = 5, -- Tempo restante até a onda começar
                    entradaOnda = 5 -- Primeiro bárbaro entra após 1 segundo
                  },
                Onda
                  { inimigosOnda = [ Inimigo (2, 1) Sul 50 0.01 99 10 []], -- Segundo bárbaro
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




