module Tempo where

import LI12425
    ( Mapa,
      Torre(..),
      Posicao,
      Inimigo(..),
      Portal(..),
      posicaoPortal,
      ondasPortal,
      Onda(..),
      inimigosOnda,
      cicloOnda,
      tempoOnda,
      entradaOnda,
      inimigosJogo,
      portaisJogo,
      torresJogo,
      Base(..),
      baseJogo,
      vidaBase,
      Tempo )

import ImmutableTowers (ImmutableTowers (..), EstadoJogo(..))
import Tarefa3 (atualizaJogo,processaInimigos)
import Tarefa1
    ( adjacentes, posicaoSobreTerra, posicaoValida, validaTorres )
import Tarefa2 (distancia)
import Data.List (minimumBy)
import Data.Function (on)

-- Atualiza o estado do jogo com base no tempo decorrido
reageTempo :: Tempo -> ImmutableTowers -> ImmutableTowers
reageTempo tempo it
    | estadoJogo it == JogoAtivo =
        let jogoAtualizado = atualizaJogo tempo (jogoAtual it) -- Atualiza o jogo
            torresValidas = validaTorres (mapa it) (torresJogo jogoAtualizado) -- Verifica torres válidas

            -- Move os inimigos existentes e aplica danos contínuos
            inimigosAtualizados =
                filter ((> 0) . vidaInimigo) $
                atualizaInimigos (mapa it) basePos $
                aplicaDanoTorres (torresJogo jogoAtualizado) (inimigosJogo jogoAtualizado)

            -- Processa os inimigos que atingiram a base
            (inimigosRestantes, danoBase) = foldl processaInimigo ([], 0) inimigosAtualizados

            -- Reduz a vida da base com o dano acumulado
            baseAtual = baseJogo jogoAtualizado
            novaVidaBase = vidaBase baseAtual - fromIntegral danoBase
            novaBase = baseAtual { vidaBase = novaVidaBase }

            -- Atualiza os portais para lançar novos inimigos
            (novosInimigos, novosPortais) = unzip (map extraiInimigosDosPortais (portaisJogo jogoAtualizado))

            -- Adiciona os novos inimigos aos inimigos restantes
            inimigosFinal = inimigosRestantes ++ concat novosInimigos

            -- Atualiza o estado do jogo
            jogoFinal = jogoAtualizado { inimigosJogo = inimigosFinal, portaisJogo = novosPortais, baseJogo = novaBase }
        in if not torresValidas || novaVidaBase <= 0
            then it { estadoJogo = Fim False } -- Termina o jogo se as torres não forem válidas ou a base estiver sem vida
            else it { jogoAtual = jogoFinal }
    | otherwise = it
  where
    basePos = (fromIntegral bx, fromIntegral by)
      where (bx, by) = basePosition it

    -- Verifica se o inimigo atingiu a base e acumula o dano
    processaInimigo (restantes, dano) inimigo
      | atingiuBase inimigo basePos = (restantes, dano + round (ataqueInimigo inimigo))
      | otherwise = (inimigo : restantes, dano)

    -- Determina se um inimigo atingiu a base
    atingiuBase inimigo posBase =
        let (xi, yi) = posicaoInimigo inimigo
            (xb, yb) = posBase
        in sqrt ((xi - xb)^2 + (yi - yb)^2) < 1 -- Verifica a distância

atualizaInimigos :: Mapa -> Posicao -> [Inimigo] -> [Inimigo]
atualizaInimigos mapa basePos inimigos =
  filter (not . chegouNaBase basePos) (map (moveInimigo mapa basePos) inimigos)

chegouNaBase :: Posicao -> Inimigo -> Bool
chegouNaBase (bx, by) (Inimigo (ix, iy) _ _ _ _ _ _) =
  sqrt ((bx - ix)^2 + (by - iy)^2) < 0.1 -- Considera o inimigo na base se estiver muito próximo

moveInimigo :: Mapa -> Posicao -> Inimigo -> Inimigo
moveInimigo mapa base inimigo@(Inimigo (x, y) _ vida vel ataque butim efeitos)
  -- Força o inimigo a mover-se diretamente para a base se estiver suficientemente próximo
  | distancia (x, y) base <= vel = inimigo { posicaoInimigo = base }
  -- Movimento normal para posições válidas
  | otherwise =
      let proximos = adjacentes (x, y)
          valido = filter (\(nx, ny) -> posicaoValida mapa (floor ny) (floor nx) && posicaoSobreTerra mapa (nx, ny)) proximos
          melhor = escolherMelhorPosicao valido base
      in case melhor of
          Just (nx, ny) -> inimigo { posicaoInimigo = moverGradualmente (x, y) (nx, ny) vel }
          Nothing -> inimigo -- Sem movimentos válidos, mantém posição
  where
    -- Seleciona a posição mais próxima da base
    escolherMelhorPosicao :: [Posicao] -> Posicao -> Maybe Posicao
    escolherMelhorPosicao [] _ = Nothing
    escolherMelhorPosicao posicoes destino =
      Just $ minimumBy (compare `on` (`distancia` destino)) posicoes

    -- Movimenta o inimigo gradualmente em direção ao destino
    moverGradualmente :: Posicao -> Posicao -> Float -> Posicao
    moverGradualmente (x1, y1) (x2, y2) vel =
      let dx = x2 - x1
          dy = y2 - y1
          dist = sqrt (dx^2 + dy^2)
          fator = min 1 (vel / dist)
      in (x1 + dx * fator, y1 + dy * fator)

    -- Calcula a distância euclidiana
    distancia (x1, y1) (x2, y2) = sqrt ((x2 - x1)^2 + (y2 - y1)^2)

extraiInimigosDosPortais :: Portal -> ([Inimigo], Portal)
extraiInimigosDosPortais portal@(Portal { posicaoPortal = pos, ondasPortal = [] }) =
    ([], portal) -- Sem ondas, nada é extraído
extraiInimigosDosPortais portal@(Portal { ondasPortal = (onda:resto) }) =
    if entradaOnda onda <= 0 && tempoOnda onda <= 0 -- Verifica se a onda está pronta para liberar inimigos
    then (inimigosOnda onda, portal { ondasPortal = resto }) -- Remove inimigos e atualiza a onda
    else ([], portal { ondasPortal = (onda { entradaOnda = entradaOnda onda - 1 }):resto })

atualizaTempoOndas :: Tempo -> [Portal] -> [Portal]
atualizaTempoOndas delta = map atualizaPortal
  where
    atualizaPortal portal@(Portal { ondasPortal = ondas }) =
        portal { ondasPortal = map atualizaOnda ondas }
    atualizaOnda onda =
        onda { entradaOnda = max 0 (entradaOnda onda - delta) } -- Reduz o tempo restante para entrada

aplicaDanoTorres :: [Torre] -> [Inimigo] -> [Inimigo]
aplicaDanoTorres torres inimigos =
    foldl (flip aplicaDanoTorre) inimigos torres

aplicaDanoTorre :: Torre -> [Inimigo] -> [Inimigo]
aplicaDanoTorre torre = map (\inimigo -> if distancia (posicaoTorre torre) (posicaoInimigo inimigo) <= alcanceTorre torre
                     then inimigo { vidaInimigo = max 0 (vidaInimigo inimigo - danoTorre torre) }
                     else inimigo)
