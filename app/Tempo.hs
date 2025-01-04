module Tempo where

import ImmutableTowers (ImmutableTowers (..), EstadoJogo(..))
import LI12425 (Tempo) 

reageTempo :: Tempo -> ImmutableTowers -> ImmutableTowers
reageTempo _ it 
    | estadoJogo it == Jogo = it 
    | otherwise = it
