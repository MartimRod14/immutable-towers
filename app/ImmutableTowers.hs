module ImmutableTowers
  ( ImmutableTowers(..)
  , EstadoJogo(..)
  , Dificuldade(..)
  , jogoInicial
  , inicializaJogo
  , estadoInicial
  ) where

import LI12425
import Graphics.Gloss (Picture)

-- | Estados possíveis do jogo
data EstadoJogo = Menu | MenuDificuldade | JogoAtivo | Fim Bool
    deriving (Eq, Show)

-- | Níveis de dificuldade do jogo
data Dificuldade = Facil | Medio | Dificil
  deriving (Eq, Show)

-- | Estrutura principal do estado do jogo
data ImmutableTowers = ImmutableTowers
  { estadoJogo :: EstadoJogo        -- Estado atual do jogo
  , jogoAtual :: Jogo               -- Dados do jogo atual
  , mapa :: Mapa                    -- Mapa atual
  , imagensCarregadas :: [(String, Picture)] -- Imagens carregadas
  , creditos :: Int                 -- Créditos disponíveis
  , loja :: Loja                    -- Loja de torres
  , basePosition :: (Int, Int)      -- Posição da base
  , torres :: [Torre]               -- Torres em jogo
  , torreEmPosicionamento :: Maybe Torre -- Torre em posicionamento
  , portais :: [(Float, Float)]     -- Posições dos portais
  , dificuldade :: Dificuldade      -- Dificuldade do jogo
  }

-- | Função para inicializar o jogo com base na dificuldade

-- | Função para inicializar o jogo com base na dificuldade
inicializaJogo :: Dificuldade -> Jogo
inicializaJogo Facil = jogoInicial
  { baseJogo = (baseJogo jogoInicial) { vidaBase = 250, creditosBase = 500 }
  , mapaJogo = inicializaMapaFacil  -- Mapa para o modo fácil
  , portaisJogo = inicializaPortaisFacil
  , lojaJogo = inicializaLojaFacil
  }
inicializaJogo Medio = jogoInicial
  { baseJogo = (baseJogo jogoInicial) { vidaBase = 200, creditosBase = 200 }
  , mapaJogo = inicializaMapaMedio  -- Mapa para o modo médio
  , portaisJogo = inicializaPortaisMedio
  , lojaJogo = inicializaLojaMedio
  }
inicializaJogo Dificil = jogoInicial
  { baseJogo = (baseJogo jogoInicial) { vidaBase = 100, creditosBase = 100 }
  , mapaJogo = inicializaMapaDificil -- Mapa para o modo difícil
  , portaisJogo = inicializaPortaisDificil
  , lojaJogo = inicializaLojaDificil
  }

-- ** Inicializadores de Componentes Básicos ** --

-- | Inicializa os dados da base do jogo
inicializaBase :: Base
inicializaBase = Base
  { vidaBase = 100
  , posicaoBase = (8, 8)
  , creditosBase = 200
  }

inicializaLoja :: Loja
inicializaLoja =
  [ (50, Torre (0, 0) 10 3 1 5 0 (Projetil Fogo (Finita 5))),
    (100, Torre (0, 0) 1 3 1 10 0 (Projetil Gelo (Finita 5))),
    (150, Torre (0, 0) 1 3 2 10 0 (Projetil Resina (Finita 10)))
  ]

inicializaPortais :: [Portal]
inicializaPortais =
  [ Portal
      { posicaoPortal = (2, 1)
      , ondasPortal =
          [ Onda
              { inimigosOnda = [Inimigo (2,1) Sul 50 0.01 100 10 []],
                cicloOnda = 3,
                tempoOnda = 5,
                entradaOnda = 5
              },
            Onda
              { inimigosOnda = [Inimigo (2, 1) Sul 50 0.01 99 10 []],
                cicloOnda = 2,
                tempoOnda = 1,
                entradaOnda = 2
              }
          ]
      }
  ]

-- | Inicializa o mapa padrão
inicializaMapa :: Mapa
inicializaMapa =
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

-- ** Mapas Específicos por Dificuldade ** --
-- | Mapa para o modo fácil
inicializaMapaFacil :: Mapa
inicializaMapaFacil =
  [ [Relva, Relva, Terra, Terra, Relva, Relva, Relva, Relva],
    [Relva, Relva, Relva, Terra, Relva, Relva, Relva, Relva],
    [Relva, Relva, Terra, Terra, Terra, Relva, Relva, Relva],
    [Relva, Relva, Relva, Relva, Terra, Relva, Relva, Relva],
    [Relva, Relva, Relva, Relva, Terra, Terra, Relva, Relva],
    [Relva, Relva, Relva, Relva, Relva, Relva, Terra, Relva],
    [Relva, Relva, Agua, Relva, Relva, Relva, Terra, Relva],
    [Relva, Relva, Relva, Relva, Relva, Relva, Terra, Terra]
  ]

-- | Mapa para o modo médio
inicializaMapaMedio :: Mapa
inicializaMapaMedio =
  [ [Relva, Relva, Terra, Relva, Relva, Terra, Relva, Agua, Relva],
    [Relva, Terra, Terra, Relva, Relva, Terra, Relva, Relva, Relva],
    [Relva, Relva, Terra, Terra, Terra, Relva, Relva, Relva, Relva],
    [Relva, Relva, Relva, Relva, Terra, Relva, Relva, Relva, Relva],
    [Relva, Relva, Relva, Relva, Terra, Terra, Terra, Relva, Relva],
    [Relva, Relva, Relva, Relva, Relva, Relva, Terra, Relva, Relva],
    [Agua, Relva, Agua, Relva, Relva, Relva, Terra, Relva, Relva],
    [Relva, Relva, Agua, Relva, Relva, Relva, Terra, Terra, Relva]
  ]

-- | Mapa maior e mais desafiador para o modo difícil
inicializaMapaDificil :: Mapa
inicializaMapaDificil =
  [ [Relva, Relva, Terra, Relva, Relva, Relva, Relva, Agua, Relva, Relva, Relva],
    [Relva, Relva, Terra, Relva, Relva, Relva, Relva, Agua, Relva, Relva, Relva],
    [Relva, Relva, Terra, Terra, Terra, Relva, Relva, Agua, Agua, Relva, Relva],
    [Relva, Relva, Relva, Relva, Terra, Relva, Relva, Relva, Relva, Relva, Relva],
    [Relva, Relva, Relva, Relva, Terra, Terra, Terra, Relva, Relva, Relva, Relva],
    [Relva, Relva, Relva, Relva, Relva, Relva, Terra, Relva, Relva, Relva, Relva],
    [Agua, Agua, Relva, Relva, Relva, Relva, Terra, Relva, Relva, Relva, Relva],
    [Relva, Agua, Agua, Relva, Relva, Relva, Terra, Relva, Relva, Relva, Relva],
    [Relva, Relva, Agua, Relva, Relva, Relva, Terra, Terra, Terra, Relva, Relva]
  ]


-- ** Portais por Dificuldade ** --

-- | Portais no modo fácil
inicializaPortaisFacil :: [Portal]
inicializaPortaisFacil =
  [ Portal
      { posicaoPortal = (2, 1)
      , ondasPortal =
          [ Onda
              { inimigosOnda = [Inimigo (2, 1) Sul 30 0.01 50 5 [] | _ <- [1..3]],
                cicloOnda = 5,
                tempoOnda = 10,
                entradaOnda = 5
              }
          ]
      }
  ]

-- | Portais no modo médio
inicializaPortaisMedio :: [Portal]
inicializaPortaisMedio =
  [ Portal
      { posicaoPortal = (2, 1)
      , ondasPortal =
          [ Onda
              { inimigosOnda = [Inimigo (2, 1) Sul 40 0.02 75 7 [] | _ <- [1..6]],
                cicloOnda = 4,
                tempoOnda = 7,
                entradaOnda = 4
              }
          ]
      }
  ]

-- | Portais no modo difícil
inicializaPortaisDificil :: [Portal]
inicializaPortaisDificil =
  [ Portal
      { posicaoPortal = (2, 1)
      , ondasPortal =
          [ Onda
              { inimigosOnda = [Inimigo (2, 1) Sul 50 0.03 100 10 [] | _ <- [1..10]],
                cicloOnda = 3,
                tempoOnda = 5,
                entradaOnda = 4
              }
          ]
      }
  ]

-- ** Lojas por Dificuldade ** --


-- | Loja no modo fácil
inicializaLojaFacil :: Loja
inicializaLojaFacil =
  [ (50, Torre (0, 0) 20 4 2 4 0 (Projetil Fogo (Finita 5))),
    (100, Torre (0, 0) 5 5 1 8 0 (Projetil Gelo (Finita 5))),
    (150, Torre (0, 0) 5 5 3 8 0 (Projetil Resina (Finita 10)))
  ]

-- | Loja no modo médio
inicializaLojaMedio :: Loja
inicializaLojaMedio =
  [ (50, Torre (0, 0) 12 3 1 5 0 (Projetil Fogo (Finita 5))),
    (100, Torre (0, 0) 3 4 1 8 0 (Projetil Gelo (Finita 5))),
    (150, Torre (0, 0) 3 4 2 8 0 (Projetil Resina (Finita 10)))
  ]

-- | Loja no modo difícil
inicializaLojaDificil :: Loja
inicializaLojaDificil =
  [ (50, Torre (0, 0) 15 3 1 5 0 (Projetil Fogo (Finita 5))),
    (100, Torre (0, 0) 2 3 1 10 0 (Projetil Gelo (Finita 5))),
    (150, Torre (0, 0) 2 3 2 10 0 (Projetil Resina (Finita 10)))
  ]

-- ** Inicialização Geral ** --

-- | Inicializador do jogo padrão
jogoInicial :: Jogo
jogoInicial = Jogo
  { baseJogo = inicializaBase
  , mapaJogo = inicializaMapa
  , portaisJogo = inicializaPortais
  , torresJogo = []
  , inimigosJogo = []
  , lojaJogo = inicializaLoja
  }
-- | Estado inicial do ImmutableTowers
estadoInicial :: ImmutableTowers
estadoInicial = ImmutableTowers
  { estadoJogo = Menu
  , jogoAtual = inicializaJogo Medio
  , mapa = inicializaMapa
  , imagensCarregadas = []
  , creditos = 200
  , loja = inicializaLoja
  , basePosition = (8, 8)
  , torres = []
  , torreEmPosicionamento = Nothing
  , portais = [(2, 1)]
  , dificuldade = Medio
  }