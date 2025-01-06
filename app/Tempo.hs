module Tempo where

import LI12425 
import ImmutableTowers (ImmutableTowers (..), EstadoJogo(..))
import LI12425 (Tempo) 

reageTempo :: Tempo -> ImmutableTowers -> ImmutableTowers
reageTempo _ it 
    | estadoJogo it == JogoAtivo = it 
    | otherwise = it
