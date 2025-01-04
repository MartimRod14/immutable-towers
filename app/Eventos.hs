module Eventos where

import LI12425 (Mapa, Terreno(..))
import Graphics.Gloss.Interface.Pure.Game
import ImmutableTowers

reageEventos :: Event -> ImmutableTowers -> ImmutableTowers
reageEventos (EventKey (SpecialKey KeyEnter) Down _ _) it = 
    it { estadoJogo = Jogo }
reageEventos (EventKey (SpecialKey KeyEsc) Down _ _) it =
    it { estadoJogo = Fim False}
reageEventos _ it = it 
