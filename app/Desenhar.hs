{-|
Módulo responsável por carregar imagens e desenhar os diferentes componentes
do jogo "Immutable Towers", incluindo o menu, o mapa, os inimigos, as torres,
e os projéteis.
-}
module Desenhar where

import LI12425 (Mapa, Terreno(..), Torre(..), Projetil(..), tipoProjetil, TipoProjetil(..),  Inimigo(..), Jogo(..), inimigosJogo, Creditos, Loja, Base(..), Posicao)
import Graphics.Gloss
import ImmutableTowers (ImmutableTowers (..), EstadoJogo(..))
import Tarefa2

data NomeImagem = RelvaImagem | TerraImagem | AguaImagem deriving (Eq, Ord, Show)

-- Função para carregar as imagens
loadImagens :: IO [(String, Picture)]
loadImagens = do
    imgRelva <- loadBMP "assets/relva.bmp"
    imgTerra <- loadBMP "assets/terra.bmp"
    imgAgua <- loadBMP "assets/agua.bmp"
    imgBase <- loadBMP "assets/base.bmp"
    --imgTorre <- loadBMP "assets/torre.bmp"
    imgPortal <- loadBMP "assets/portal.bmp" 
    imgMoeda <- loadBMP "assets/moeda.bmp"
    imgInimigo <- loadBMP "assets/inimigo.bmp"
    imgFundo <- loadBMP "assets/fundo.bmp"
    imgFloco <- loadBMP "assets/floco.bmp"
    imgFogo <- loadBMP "assets/fogo.bmp"
    imgResina <- loadBMP "assets/resina.bmp"
    imgTorreGelo <- loadBMP "assets/torreGelo.bmp"
    imgTorreFogo <- loadBMP "assets/torreFogo.bmp"
    imgTorreResina <- loadBMP "assets/torreResina.bmp"

    return [ ("Relva", imgRelva)
           , ("Terra", imgTerra)
           , ("Agua", imgAgua)
           , ("Base", imgBase)
           , ("Inimigo", imgInimigo)
           --, ("Torre", imgTorre)
           , ("Portal", imgPortal)  
           , ("Moeda", imgMoeda)
           , ("Moeda", imgMoeda)
           , ("Inimigo", imgInimigo)
           , ("Fundo", imgFundo)
           , ("Floco", imgFloco)
           , ("Fogo", imgFogo)
           , ("Resina", imgResina)
           , ("TorreGelo", imgTorreGelo)
           , ("TorreFogo", imgTorreFogo)
           , ("TorreResina", imgTorreResina)

           ]

-- | Desenha a tela principal com base no estado atual do jogo.
desenha :: [(String, Picture)] -> ImmutableTowers -> Picture
desenha imagens it = case estadoJogo it of 
    Menu -> desenhaMenu imagens
    MenuDificuldade -> desenhaMenuDificuldade imagens
    JogoAtivo -> desenhaJogo imagens it 
    Fim venceu -> desenhaFim venceu

-- | Desenha o estado do jogo
desenhaJogo :: [(String, Picture)] -> ImmutableTowers -> Picture
desenhaJogo imagens it = Pictures
  [ desenhaMapa (mapa it) imagens,
    desenhaBase imagens it, -- Base do jogador
    Translate (-100) 400 (Scale 0.2 0.2 (Text "Bem-vindo ao Immutable Towers!")),
    Pictures [desenhaTextoComMoeda imagens (creditos it)],
    Translate (-600) (-100) $ desenhaLoja (loja it),
    Pictures (map (desenhaInimigoComVida imagens) (inimigosJogo (jogoAtual it))),
    Pictures (map desenhaBarraVida (inimigosJogo (jogoAtual it))),
    desenhaProjeteis (torres it) (inimigosJogo (jogoAtual it)),
    case torreEmPosicionamento it of
        Just _ -> Translate (-300) (300) (Scale 0.3 0.3 (Text "Escolha um bloco para posicionar a torre!"))
        Nothing -> Blank,
    Pictures (map (desenhaTorre imagens) (torres it)),
    desenhaBarraVidaBase it,
    desenhaPortais imagens (portais it),
    desenhaInimigos imagens (inimigosJogo (jogoAtual it)),
    desenhaTextoVidaBase
  ]


-- | Desenha o menu de seleção de dificuldade.
desenhaMenuDificuldade :: [(String, Picture)] -> Picture
desenhaMenuDificuldade _ = Pictures
    [ Translate (-300) 150 $ Scale 0.3 0.3 $ Text "1. Facil"
    , Translate (-300) 0 $ Scale 0.3 0.3 $ Text "2. Medio"
    , Translate (-300) (-150) $ Scale 0.3 0.3 $ Text "3. Dificil"
    , Translate (-400) 300 $ Scale 0.5 0.5 $ Text "Escolha o nivel de dificuldade:"
    ]

-- | Desenha o menu inicial do jogo.
desenhaMenu :: [(String, Picture)] -> Picture
desenhaMenu imagens =
    let imgFundo = case lookup "Fundo" imagens of
                     Just img ->  img -- Escala e centraliza a imagem
                     Nothing  -> Blank
    in Pictures
        [ imgFundo]

-- | Desenha Barra de Vida do Inimigo
desenhaInimigoComVida :: [(String, Picture)] -> Inimigo -> Picture
desenhaInimigoComVida imagens inimigo@(Inimigo (x, y) _ _ _ _ _ projeteis) =
  let 
    imgInimigo = case lookup "Inimigo" imagens of
                   Just img -> Scale 0.75 0.75 img
                   Nothing  -> Blank

    -- Verifica os tipos de projéteis que estão afetando o inimigo
    efeitos = 
      [ ("Floco", Gelo, 0 :: Int)    -- Efeito de Gelo (posição horizontal deslocada de 0)
      , ("Fogo", Fogo, 20 :: Int)    -- Efeito de Fogo (deslocamento para a direita)
      , ("Resina", Resina, -20 :: Int) -- Efeito de Resina (deslocamento para a esquerda)
      ]

    -- Filtra os efeitos ativos e associa suas imagens
    imagensEfeitos = 
      [ case lookup nome imagens of
          Just img -> Translate (x * tamanhoBloco - 150 + fromIntegral offsetX) (150 - y * tamanhoBloco + 40) $ Scale 0.5 0.5 img
          Nothing -> Blank
      | (nome, tipo, offsetX) <- efeitos, any (\p -> tipoProjetil p == tipo) projeteis
      ]
  in Pictures
       [ Translate (x * tamanhoBloco - 150) (150 - y * tamanhoBloco) imgInimigo, -- Desenha o inimigo
         Pictures imagensEfeitos, -- Desenha todos os efeitos ativos lado a lado
         desenhaBarraVida inimigo -- Adiciona a barra de vida
       ]





desenhaFim :: Bool -> Picture 
desenhaFim venceu = Pictures
  [ Translate (-200) 100 $ Scale 0.5 0.5 $ Text mensagem,
    Translate (-200) (-50) $ Scale 0.3 0.3 $ Text "Pressione V para voltar ao Menu",
    Translate (-200) (-100) $ Scale 0.3 0.3 $ Text "Pressione Esc para sair do Jogo"
  ]
  where
    mensagem
      | venceu    = "Voce Venceu! Parabens!"
      | otherwise = "Voce perdeu! Tente novamente!"

tamanhoBloco :: Float 
tamanhoBloco = 75

-- | Desenha o mapa do jogo.
desenhaMapa :: Mapa -> [(String, Picture)] -> Picture
desenhaMapa mapa imagens = Pictures $ concatMap (desenhaLinha imagens) (zip [0..] mapa)

-- | Desenha uma linha do mapa.
desenhaLinha :: [(String, Picture)] -> (Int, [Terreno]) -> [Picture]
desenhaLinha imagens (linha, terrenos) = 
    [ Translate colunaPos linhaPos (desenhaTerreno imagens terreno)
    | (coluna, terreno) <- zip ([0..] :: [Int]) terrenos
    , let colunaPos = fromIntegral coluna * tamanhoBloco - 150
          linhaPos = 150 - fromIntegral linha * tamanhoBloco
    ]

-- | Desenha a base do jogador.
desenhaBase :: [(String, Picture)] -> ImmutableTowers -> Picture
desenhaBase imagens it =
  case lookup "Base" imagens of
    Just imgBase ->
      let vida = vidaBase (baseJogo (jogoAtual it))
          corBase = if vida > 50 then green else if vida > 20 then yellow else red
      in Color corBase $ Translate
           (fromIntegral (snd (basePosition it)) * tamanhoBloco - 150)
           (150 - fromIntegral (fst (basePosition it)) * tamanhoBloco)
           (Scale 1.2 1.2 imgBase)
    Nothing -> Blank

-- | Desenha a barra de vida da base.
desenhaBarraVidaBase :: ImmutableTowers -> Picture
desenhaBarraVidaBase it =
    let vida = vidaBase (baseJogo (jogoAtual it))  
        proporcaoVida = vida / 100  
        larguraTotal = 200  
        alturaBarra = 20    
        cor = makeColor (1 - proporcaoVida) proporcaoVida 0 1 
        xPos = -600  
        yPos = -150 
    in Translate xPos yPos $ Color cor $ rectangleSolid (larguraTotal * proporcaoVida) alturaBarra

-- | Desenha um tipo de terreno específico.
desenhaTerreno :: [(String, Picture)] -> Terreno -> Picture
desenhaTerreno imagens terreno =
    case lookup (nomeTerreno terreno) imagens of
        Just imagem -> imagem
        Nothing -> Blank 

-- | Retorna o nome associado a um tipo de terreno.
nomeTerreno :: Terreno -> String
nomeTerreno Relva = "Relva"
nomeTerreno Terra = "Terra"
nomeTerreno Agua = "Agua"

-- | Desenha a loja de torres.
desenhaLoja :: Loja -> Picture
desenhaLoja loja = Pictures $ 
  [ Translate (-300) 320 desenhaTextoLoja, Translate (-300) (-300) desenhaInstrucaoLoja
  ] ++ zipWith desenhaItemLoja [1..] loja -- Começa em 1 para refletir teclas 1, 2, 3

-- | Desenha os detalhes de um item da loja.
desenhaItemLoja :: Int -> (Creditos, Torre) -> Picture
desenhaItemLoja idx (preco, torre) = 
  Translate (-300) (300 - fromIntegral idx * 40) $ -- Ajusta a posição vertical
  Scale 0.15 0.15 $ 
  Text (show idx  ++ ". Preco: " ++ show preco ++ " | Dano: " ++ show (danoTorre torre) ++ " | Alcance: " ++ show (alcanceTorre torre) ++ " | Tipo: " ++ show (tipoProjetil (projetilTorre torre)))

-- | Desenha o título da loja.
desenhaTextoLoja :: Picture
desenhaTextoLoja =
    Scale 0.5 0.5 (Text "Loja:")

-- | Desenha as instruções para usar a loja.
desenhaInstrucaoLoja :: Picture
desenhaInstrucaoLoja =
  Scale 0.15 0.15 (Text "Pressione o numero da torre que pretende comprar.")

-- | Desenha uma torre no mapa.
desenhaTorre :: [(String, Picture)] -> Torre -> Picture
desenhaTorre imagens torre =
  let tipo = tipoProjetil (projetilTorre torre)
      imgTorre = case tipo of
        Fogo   -> lookup "TorreFogo" imagens
        Gelo   -> lookup "TorreGelo" imagens
        Resina -> lookup "TorreResina" imagens
  in case imgTorre of
       Just img -> Translate (fst (posicaoTorre torre) * tamanhoBloco - 150)
                              (150 - snd (posicaoTorre torre) * tamanhoBloco)
                              img
       Nothing -> Blank -- Caso a imagem não seja encontrada

 -- | Desenha os portais no mapa
desenhaPortais :: [(String, Picture)] -> [(Float, Float)] -> Picture
desenhaPortais imagens portais =
  Pictures [Translate (x * tamanhoBloco - 150) (150 - (y-1) * tamanhoBloco) imgPortal | (x, y) <- portais]
  where
    imgPortal = case lookup "Portal" imagens of
      Just img -> img
      Nothing  -> Blank

-- | Desenha o texto com a quantidade de créditos disponíveis.
desenhaTextoComMoeda :: [(String, Picture)] -> Int -> Picture
desenhaTextoComMoeda imagens creditos = Pictures
  [ Translate (-800) 300 $ Scale 0.2 0.2 $ Text ("Creditos: " ++ show creditos), -- Texto com créditos
    Translate (comprimentoTexto + 50) 310 imgMoeda  
  ]
  where
    imgMoeda = case lookup "Moeda" imagens of
      Just img -> Scale 0.5 0.5 img -- Ajusta o tamanho da moeda
      Nothing  -> Blank
    comprimentoTexto = -800 + fromIntegral (length ("Créditos: " ++ show creditos) * 10) -- Calcula o comprimento do texto

-- | Desenha os inimigos no mapa.
desenhaInimigos :: [(String, Picture)] -> [Inimigo] -> Picture
desenhaInimigos imagens inimigos =
  Pictures [Translate (x * tamanhoBloco - 150) (150 - y * tamanhoBloco) imgInimigo | Inimigo (x, y) _ _ _ _ _ _ <- inimigos]
  where
    imgInimigo = case lookup "Inimigo" imagens of
      Just img -> Scale 0.75 0.75 img
      Nothing  -> Blank


-- Busca a imagem correspondente ao tipo de terreno
buscaImagem :: NomeImagem -> [(NomeImagem, Picture)] -> Picture
buscaImagem nome imgs = case lookup nome imgs of
  Just img -> img
  Nothing  -> Blank


-- | Desenha a barra de vida de um inimigo.
desenhaBarraVida :: Inimigo -> Picture
desenhaBarraVida inimigo =
    let vida = max 0 (vidaInimigo inimigo) -- Obtém a vida atual
        proporcaoVida = vida / 100         -- Supondo que a vida máxima é 100
        larguraTotal = 50                 -- Largura da barra
        alturaBarra = 5                   -- Altura da barra
        cor = makeColor (1 - proporcaoVida) proporcaoVida 0 1 -- Gradiente de verde para vermelho
        (x, y) = posicaoInimigo inimigo
    in Translate (x * tamanhoBloco - 150) (150 - y * tamanhoBloco + 20) $ Color cor $ rectangleSolid (larguraTotal * proporcaoVida) alturaBarra


-- | Desenha projéteis disparados pelas torres.
desenhaProjeteis :: [Torre] -> [Inimigo] -> Picture
desenhaProjeteis torres inimigos =
    Pictures
      [ desenhaProjetil (posicaoInimigo inimigo) (posicaoTorre torre)
      | torre <- torres, tempoTorre torre == 0, -- Apenas torres prontas para disparar
        inimigo <- inimigos, -- Considera todos os inimigos
        distancia (posicaoTorre torre) (posicaoInimigo inimigo) <= alcanceTorre torre -- Apenas inimigos no alcance
      ]
  where
    -- Função auxiliar para desenhar um único projétil indo rapidamente até o inimigo
    desenhaProjetil :: Posicao -> Posicao -> Picture
    desenhaProjetil (xInimigo, yInimigo) (xTorre, yTorre) =
        let 
            dx = xInimigo - xTorre
            dy = yInimigo - yTorre
            -- Projéteis se movem diretamente para o inimigo
            velocidade = 1.5 -- Ajuste o fator de velocidade conforme necessário
            (xProj, yProj) = (xTorre + dx * velocidade, yTorre + dy * velocidade)
        in Color red $ Translate (xProj * tamanhoBloco - 150) (150 - yProj * tamanhoBloco) (Circle 5) -- Desenha o projétil

-- | Texto indicando a vida da base.
desenhaTextoVidaBase :: Picture
desenhaTextoVidaBase =
  Translate (-700) (-125) $ Scale 0.20 0.20 $ Text ("Vida da Base: ")
