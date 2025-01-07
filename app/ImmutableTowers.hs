module ImmutableTowers (
    ImmutableTowers(..),
    EstadoJogo(..),
    exemploMapa,
    lojaInicial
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


