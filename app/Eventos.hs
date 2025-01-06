module Eventos where

import LI12425 ()
import Graphics.Gloss.Interface.Pure.Game
import ImmutableTowers

reageEventos :: Event -> ImmutableTowers -> ImmutableTowers
reageEventos (EventKey (SpecialKey KeyEnter) Down _ _) it = 
    it { estadoJogo = JogoAtivo }
reageEventos (EventKey (SpecialKey KeyEsc) Down _ _) it =
    it { estadoJogo = Fim False}
reageEventos (EventKey (Char '1') Down _ _) it 
    | creditos it >= 100 = it { creditos = creditos it - 100 }
reageEventos (EventKey (Char '2') Down _ _) it
    | creditos it >= 50 = it { creditos = creditos it - 50 }
reageEventos _ it = it 
