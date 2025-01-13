module ImmutableTowers
  ( ImmutableTowers(..)
  , EstadoJogo(..)
  , Dificuldade(..)
  , jogoInicial
  , inicializaJogo  -- Adicione esta linha
  , estadoInicial
  ) where

import LI12425
import Graphics.Gloss (Picture)

data EstadoJogo = Menu | MenuDificuldade | JogoAtivo | Fim Bool
    deriving (Eq, Show)

-- Tipos de dificuldade
data Dificuldade = Facil | Medio | Dificil
  deriving (Eq, Show)

-- Função auxiliar para inicializar o jogo com base na dificuldade
inicializaJogo :: Dificuldade -> Jogo
inicializaJogo Facil = jogoInicial { baseJogo = (baseJogo jogoInicial) { vidaBase = 150, creditosBase = 300 } }
inicializaJogo Medio = jogoInicial -- Sem alterações
inicializaJogo Dificil = jogoInicial { baseJogo = (baseJogo jogoInicial) { vidaBase = 50, creditosBase = 100 } }


data ImmutableTowers = ImmutableTowers
  { estadoJogo :: EstadoJogo
  , jogoAtual :: Jogo
  , mapa :: Mapa
  , imagensCarregadas :: [(String, Picture)]
  , creditos :: Int
  , loja :: Loja
  , basePosition :: (Int, Int)
  , torres :: [Torre]
  , torreEmPosicionamento :: Maybe Torre
  , portais :: [(Float, Float)]
  , dificuldade :: Dificuldade
  }

-- Inicializadores de componentes do jogo
inicializaBase :: Base
inicializaBase = Base
  { vidaBase = 100
  , posicaoBase = (8, 8)
  , creditosBase = 200
  }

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

-- Inicializador do jogo
jogoInicial :: Jogo
jogoInicial = Jogo
  { baseJogo = inicializaBase
  , mapaJogo = inicializaMapa
  , portaisJogo = inicializaPortais
  , torresJogo = []
  , inimigosJogo = []
  , lojaJogo = inicializaLoja
  }

-- Estado inicial do ImmutableTowers
-- Estado inicial do ImmutableTowers
estadoInicial :: ImmutableTowers
estadoInicial = ImmutableTowers
  { estadoJogo = Menu
  , jogoAtual = inicializaJogo Medio -- Dificuldade padrão
  , mapa = inicializaMapa
  , imagensCarregadas = []
  , creditos = 200
  , loja = inicializaLoja
  , basePosition = (8, 8)
  , torres = []
  , torreEmPosicionamento = Nothing
  , portais = [(2, 1)]
  , dificuldade = Medio -- Dificuldade padrão
  }