module ImmutableTowers (
    ImmutableTowers(..),
    EstadoJogo(..),
    exemploMapa
) where


import LI12425
import Graphics.Gloss (Picture)

data EstadoJogo = Menu | Jogo | Fim Bool 
    deriving (Eq, Show)

data ImmutableTowers = ImmutableTowers
  { estadoJogo :: EstadoJogo    
  , mapa :: Mapa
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

