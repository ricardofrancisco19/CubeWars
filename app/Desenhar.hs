module Desenhar where

import Graphics.Gloss.Relative

import Worms

import Labs2025

import Tarefa0_geral

import Tarefa0_2025

import Tarefa1

import Tarefa3 

import Tempo

-- | Função que desenha o estado do jogo no Gloss.
desenha :: Worms -> Frame
desenha w = case tela w of
             Menu op   -> desenhaMenu op (menuImagens w)
             TutorialM -> desenhaTutorial (stats w) 
             Jogo      -> if validaEstado (estado w) then desenhaEstado (terrenos w) (personagens w) (minSelect w) (arma w) (objetos w) (stats w) (estado w) (estadoA w) else (absolute blank)

-- | Função que desenha o jogo (mapa, objetos e personagens) e as stats dos personagens 
desenhaEstado :: TexturasT -> TexturasP -> NumMinhoca -> Maybe TipoArma -> TexturasO -> TexturasM -> Estado -> Estado -> Frame
desenhaEstado textT textP nm ta textO textM e ea = Frames [jogo,stats]
            where
            (m:ms)      = mapaEstado e
            colunas     = length m
            linhas      = length (m:ms)
            terrenos    = grid colunas linhas (desenhaMapa e textT)
            personagens = grid colunas linhas (desenhaMinhoca e textP ea ta)
            objetos     = grid colunas linhas (desenhaObjeto e ea textO)
            jogo        = Zoom 1 0.75 alignTop $ Frames [terrenos,personagens,objetos]
            stats       = Zoom 1 0.25 alignBottom $ (grid 4 1 (desenhaStats textM (minhocasEstado e) nm ta)) 

-- | Função que desenha um mapa dado no Gloss 
desenhaMapa :: Estado -> TexturasT -> Int -> Int -> Frame
desenhaMapa e textT i j = t'
            where Just t = encontraPosicaoMatriz (i,j) (mapaEstado e)
                  Just t' = lookup t textT

-- | Função responsável por desenhar os personagens e as suas animações (consoante o disparo, movimento e vida) no Gloss
desenhaMinhoca :: Estado -> TexturasP -> Estado -> Maybe TipoArma -> Int -> Int -> Frame 
desenhaMinhoca e textP ea ta i j

 | morta                  = grave -- Sprite da minhoca morta

--Sprites do Steve com bazuca
 | usaBazuca && dNorte    && pSteve = sBzNt
 | usaBazuca && dSul      && pSteve = sBzSl
 | usaBazuca && dEste     && pSteve = sBzEs
 | usaBazuca && dOeste    && pSteve = sBzOs
 | usaBazuca && dNordeste && pSteve = sBzNe
 | usaBazuca && dNoroeste && pSteve = sBzNo
 | usaBazuca && dSudeste  && pSteve = sBzSe
 | usaBazuca && dSudoeste && pSteve = sBzSo

--Sprites do Steve com mina
 | usaMina && dNorte    && pSteve = sMnNt
 | usaMina && dSul      && pSteve = sMnSl
 | usaMina && dEste     && pSteve = sMnEs
 | usaMina && dOeste    && pSteve = sMnOs
 | usaMina && dNordeste && pSteve = sMnNe
 | usaMina && dNoroeste && pSteve = sMnNo
 | usaMina && dSudeste  && pSteve = sMnSe
 | usaMina && dSudoeste && pSteve = sMnSo

--Sprites do Steve com dinamite
 | usaDinamite && (dNorte || dSudoeste || dOeste || dNoroeste) && pSteve = sDnOs
 | usaDinamite && (dSul || dSudeste || dEste || dNordeste)     && pSteve = sDnEs

--Sprites do Steve com jetpack
 | usaJetpack && mNorte     && pSteve = sJpNt
 | usaJetpack && mSul       && pSteve = sJpSl
 | usaJetpack && mEste      && pSteve = sJpEs
 | usaJetpack && mOeste     && pSteve = sJpOs
 | usaJetpack && mNordeste  && pSteve = sJpNe
 | usaJetpack && mNoroeste  && pSteve = sJpNo
 | usaJetpack && mSudeste   && pSteve = sJpSe
 | usaJetpack && mSudoeste  && pSteve = sJpSo

--Sprites do Steve com escavadora
 | usaEscavadora && (mSul || mSudeste || mEste || mNordeste)      && pSteve = sEsEs
 | usaEscavadora && (mNorte || mSudoeste || mOeste || mNoroeste)  && pSteve = sEsOs

--Sprites da Alex com bazuca
 | usaBazuca && dNorte    && pAlex = aBzNt
 | usaBazuca && dSul      && pAlex = aBzSl
 | usaBazuca && dEste     && pAlex = aBzEs
 | usaBazuca && dOeste    && pAlex = aBzOs
 | usaBazuca && dNordeste && pAlex = aBzNe
 | usaBazuca && dNoroeste && pAlex = aBzNo
 | usaBazuca && dSudeste  && pAlex = aBzSe
 | usaBazuca && dSudoeste && pAlex = aBzSo

--Sprites da Alex com mina
 | usaMina && dNorte    && pAlex = aMnNt
 | usaMina && dSul      && pAlex = aMnSl
 | usaMina && dEste     && pAlex = aMnEs
 | usaMina && dOeste    && pAlex = aMnOs
 | usaMina && dNordeste && pAlex = aMnNe
 | usaMina && dNoroeste && pAlex = aMnNo
 | usaMina && dSudeste  && pAlex = aMnSe
 | usaMina && dSudoeste && pAlex = aMnSo

--Sprites da Alex com dinamite
 | usaDinamite && (dNorte || dSudoeste || dOeste || dNoroeste) && pAlex = aDnOs
 | usaDinamite && (dSul || dSudeste || dEste || dNordeste)     && pAlex = aDnEs

--Sprites da Alex com jetpack
 | usaJetpack && mNorte     && pAlex = aJpNt
 | usaJetpack && mSul       && pAlex = aJpSl
 | usaJetpack && mEste      && pAlex = aJpEs
 | usaJetpack && mOeste     && pAlex = aJpOs
 | usaJetpack && mNordeste  && pAlex = aJpNe
 | usaJetpack && mNoroeste  && pAlex = aJpNo
 | usaJetpack && mSudeste   && pAlex = aJpSe
 | usaJetpack && mSudoeste  && pAlex = aJpSo

--Sprites da Alex com escavadora
 | usaEscavadora && (mSul || mSudeste || mEste || mNordeste)      && pAlex = aEsEs
 | usaEscavadora && (mNorte || mSudoeste || mOeste || mNoroeste)  && pAlex = aEsOs

--Sprites do Notch com bazuca
 | usaBazuca && dNorte    && pNotch = nBzNt
 | usaBazuca && dSul      && pNotch = nBzSl
 | usaBazuca && dEste     && pNotch = nBzEs
 | usaBazuca && dOeste    && pNotch = nBzOs
 | usaBazuca && dNordeste && pNotch = nBzNe
 | usaBazuca && dNoroeste && pNotch = nBzNo
 | usaBazuca && dSudeste  && pNotch = nBzSe
 | usaBazuca && dSudoeste && pNotch = nBzSo

 --Sprites do Notch com mina
 | usaMina && dNorte    && pNotch = nMnNt
 | usaMina && dSul      && pNotch = nMnSl
 | usaMina && dEste     && pNotch = nMnEs
 | usaMina && dOeste    && pNotch = nMnOs
 | usaMina && dNordeste && pNotch = nMnNe
 | usaMina && dNoroeste && pNotch = nMnNo
 | usaMina && dSudeste  && pNotch = nMnSe
 | usaMina && dSudoeste && pNotch = nMnSo

--Sprites do Notch com dinamite
 | usaDinamite && (dNorte || dSudoeste || dOeste || dNoroeste) && pNotch = nDnOs
 | usaDinamite && (dSul || dSudeste || dEste || dNordeste)     && pNotch = nDnEs

--Sprites do Notch com jetpack
 | usaJetpack && mNorte     && pNotch = nJpNt
 | usaJetpack && mSul       && pNotch = nJpSl
 | usaJetpack && mEste      && pNotch = nJpEs
 | usaJetpack && mOeste     && pNotch = nJpOs
 | usaJetpack && mNordeste  && pNotch = nJpNe
 | usaJetpack && mNoroeste  && pNotch = nJpNo
 | usaJetpack && mSudeste   && pNotch = nJpSe
 | usaJetpack && mSudoeste  && pNotch = nJpSo

--Sprites do Notch com escavadora
 | usaEscavadora && (mSul || mSudeste || mEste || mNordeste)      && pNotch = nEsEs
 | usaEscavadora && (mNorte || mSudoeste || mOeste || mNoroeste)  && pNotch = nEsOs

 --Sprites do Herobrine com bazuca
 | usaBazuca && dNorte    && pHerobrine = hBzNt
 | usaBazuca && dSul      && pHerobrine = hBzSl
 | usaBazuca && dEste     && pHerobrine = hBzEs
 | usaBazuca && dOeste    && pHerobrine = hBzOs
 | usaBazuca && dNordeste && pHerobrine = hBzNe
 | usaBazuca && dNoroeste && pHerobrine = hBzNo
 | usaBazuca && dSudeste  && pHerobrine = hBzSe
 | usaBazuca && dSudoeste && pHerobrine = hBzSo

--Sprites do Herobrine com mina
 | usaMina && dNorte     && pHerobrine = hMnNt  
 | usaMina && dSul       && pHerobrine = hMnSl
 | usaMina && dEste      && pHerobrine = hMnEs
 | usaMina && dOeste     && pHerobrine = hMnOs
 | usaMina && dNordeste  && pHerobrine = hMnNe
 | usaMina && dNoroeste  && pHerobrine = hMnNo
 | usaMina && dSudeste   && pHerobrine = hMnSe
 | usaMina && dSudoeste  && pHerobrine = hMnSo

--Sprites do Herobrine com dinamite
 | usaDinamite && (dNorte || dSudoeste || dOeste || dNoroeste) && pHerobrine = hDnOs
 | usaDinamite && (dSul || dSudeste || dEste || dNordeste)     && pHerobrine = hDnEs 

--Sprites do Herobrine com jetpack
 | usaJetpack && mNorte    && pHerobrine = hJpNt
 | usaJetpack && mSul      && pHerobrine = hJpSl
 | usaJetpack && mEste     && pHerobrine = hJpEs
 | usaJetpack && mOeste    && pHerobrine = hJpOs
 | usaJetpack && mNordeste && pHerobrine = hJpNe
 | usaJetpack && mNoroeste && pHerobrine = hJpNo
 | usaJetpack && mSudeste  && pHerobrine = hJpSe
 | usaJetpack && mSudoeste && pHerobrine = hJpSo

--Sprites do Herobrine com escavadora
 | usaEscavadora && (mSul || mSudeste || mEste || mNordeste)      && pHerobrine = hEsEs
 | usaEscavadora && (mNorte || mSudoeste || mOeste || mNoroeste)  && pHerobrine = hEsOs

 | viva && pSteve         = steve -- Sprite do Steve
 | viva && pAlex          = alex -- Sprite da Alex
 | viva && pNotch         = notch -- Sprite do Notch
 | viva && pHerobrine     = hb -- Sprite do Herobrine
 | otherwise = absolute blank -- Caso estejam fora do mapa não desenha nada

 -- Chamamento das imagens nas texturas na __Main__ para poderem ser usadas na função
    where
    Just steve    = lookup "Steve" textP
    Just alex     = lookup "Alex"  textP
    Just notch    = lookup "Notch" textP
    Just hb       = lookup "Herobrine" textP
    Just sBzNt    = lookup "sBzNt" textP
    Just sBzSl    = lookup "sBzSl" textP
    Just sBzEs    = lookup "sBzEs" textP
    Just sBzOs    = lookup "sBzOs" textP
    Just sBzNe    = lookup "sBzNe" textP
    Just sBzNo    = lookup "sBzNo" textP
    Just sBzSe    = lookup "sBzSe" textP
    Just sBzSo    = lookup "sBzSo" textP
    Just sMnNt    = lookup "sMnNt" textP
    Just sMnSl    = lookup "sMnSl" textP
    Just sMnEs    = lookup "sMnEs" textP
    Just sMnOs    = lookup "sMnOs" textP
    Just sMnNe    = lookup "sMnNe" textP
    Just sMnNo    = lookup "sMnNo" textP
    Just sMnSe    = lookup "sMnSe" textP
    Just sMnSo    = lookup "sMnSo" textP
    Just sDnEs    = lookup "sDnEs" textP
    Just sDnOs    = lookup "sDnOs" textP
    Just sJpNt    = lookup "sJpNt" textP
    Just sJpSl    = lookup "sJpSl" textP
    Just sJpEs    = lookup "sJpEs" textP
    Just sJpOs    = lookup "sJpOs" textP
    Just sJpNe    = lookup "sJpNe" textP
    Just sJpNo    = lookup "sJpNo" textP
    Just sJpSe    = lookup "sJpSe" textP
    Just sJpSo    = lookup "sJpSo" textP
    Just sEsEs    = lookup "sEsEs" textP
    Just sEsOs    = lookup "sEsOs" textP
    Just aBzNt    = lookup "aBzNt" textP
    Just aBzSl    = lookup "aBzSl" textP
    Just aBzEs    = lookup "aBzEs" textP
    Just aBzOs    = lookup "aBzOs" textP
    Just aBzNe    = lookup "aBzNe" textP
    Just aBzNo    = lookup "aBzNo" textP
    Just aBzSe    = lookup "aBzSe" textP
    Just aBzSo    = lookup "aBzSo" textP
    Just aMnNt    = lookup "aMnNt" textP
    Just aMnSl    = lookup "aMnSl" textP
    Just aMnEs    = lookup "aMnEs" textP
    Just aMnOs    = lookup "aMnOs" textP
    Just aMnNe    = lookup "aMnNe" textP
    Just aMnNo    = lookup "aMnNo" textP
    Just aMnSe    = lookup "aMnSe" textP
    Just aMnSo    = lookup "aMnSo" textP
    Just aDnEs    = lookup "aDnEs" textP
    Just aDnOs    = lookup "aDnOs" textP
    Just aJpNt    = lookup "aJpNt" textP
    Just aJpSl    = lookup "aJpSl" textP
    Just aJpEs    = lookup "aJpEs" textP
    Just aJpOs    = lookup "aJpOs" textP
    Just aJpNe    = lookup "aJpNe" textP
    Just aJpNo    = lookup "aJpNo" textP
    Just aJpSe    = lookup "aJpSe" textP
    Just aJpSo    = lookup "aJpSo" textP
    Just aEsEs    = lookup "aEsEs" textP
    Just aEsOs    = lookup "aEsOs" textP
    Just nBzNt    = lookup "nBzNt" textP
    Just nBzSl    = lookup "nBzSl" textP
    Just nBzEs    = lookup "nBzEs" textP
    Just nBzOs    = lookup "nBzOs" textP
    Just nBzNe    = lookup "nBzNe" textP
    Just nBzNo    = lookup "nBzNo" textP
    Just nBzSe    = lookup "nBzSe" textP
    Just nBzSo    = lookup "nBzSo" textP
    Just nMnNt    = lookup "nMnNt" textP
    Just nMnSl    = lookup "nMnSl" textP
    Just nMnEs    = lookup "nMnEs" textP
    Just nMnOs    = lookup "nMnOs" textP
    Just nMnNe    = lookup "nMnNe" textP
    Just nMnNo    = lookup "nMnNo" textP
    Just nMnSe    = lookup "nMnSe" textP
    Just nMnSo    = lookup "nMnSo" textP
    Just nDnEs    = lookup "nDnEs" textP
    Just nDnOs    = lookup "nDnOs" textP
    Just nJpNt    = lookup "nJpNt" textP
    Just nJpSl    = lookup "nJpSl" textP
    Just nJpEs    = lookup "nJpEs" textP
    Just nJpOs    = lookup "nJpOs" textP
    Just nJpNe    = lookup "nJpNe" textP
    Just nJpNo    = lookup "nJpNo" textP
    Just nJpSe    = lookup "nJpSe" textP
    Just nJpSo    = lookup "nJpSo" textP
    Just nEsEs    = lookup "nEsEs" textP
    Just nEsOs    = lookup "nEsOs" textP
    Just hBzNt    = lookup "hBzNt" textP
    Just hBzSl    = lookup "hBzSl" textP
    Just hBzEs    = lookup "hBzEs" textP
    Just hBzOs    = lookup "hBzOs" textP
    Just hBzNe    = lookup "hBzNe" textP
    Just hBzNo    = lookup "hBzNo" textP
    Just hBzSe    = lookup "hBzSe" textP
    Just hBzSo    = lookup "hBzSo" textP
    Just hMnNt    = lookup "hMnNt" textP
    Just hMnSl    = lookup "hMnSl" textP
    Just hMnEs    = lookup "hMnEs" textP
    Just hMnOs    = lookup "hMnOs" textP
    Just hMnNe    = lookup "hMnNe" textP
    Just hMnNo    = lookup "hMnNo" textP
    Just hMnSe    = lookup "hMnSe" textP
    Just hMnSo    = lookup "hMnSo" textP
    Just hDnEs    = lookup "hDnEs" textP
    Just hDnOs    = lookup "hDnOs" textP
    Just hJpNt    = lookup "hJpNt" textP
    Just hJpSl    = lookup "hJpSl" textP
    Just hJpEs    = lookup "hJpEs" textP
    Just hJpOs    = lookup "hJpOs" textP
    Just hJpNe    = lookup "hJpNe" textP
    Just hJpNo    = lookup "hJpNo" textP
    Just hJpSe    = lookup "hJpSe" textP
    Just hJpSo    = lookup "hJpSo" textP
    Just hEsEs    = lookup "hEsEs" textP
    Just hEsOs    = lookup "hEsOs" textP
    Just grave    = lookup "Morto" textP
    me            = minhocasEstado e
    mea           = minhocasEstado ea
    oe            = objetosEstado e
    pSteve        = Just (i,j) == posSteve me
    pAlex         = Just (i,j) == posAlex me
    pNotch        = Just (i,j) == posNotch me
    pHerobrine    = Just (i,j) == posHerobrine me
    usaBazuca     = elem (i,j) $ usouBazuca me mea
    usaJetpack    = elem (i,j) $ usouJetpack me mea
    usaEscavadora = elem (i,j) $ usouEscavadora me mea
    usaDinamite   = elem (i,j) $ usouDinamite me mea
    usaMina       = elem (i,j) $ usouMina mea me
    dNorte        = elem (i,j) $ olhaNorte oe me 
    dSul          = elem (i,j) $ olhaSul oe me
    dEste         = elem (i,j) $ olhaEste oe me 
    dOeste        = elem (i,j) $ olhaOeste oe me 
    dNordeste     = elem (i,j) $ olhaNordeste oe me 
    dNoroeste     = elem (i,j) $ olhaNoroeste oe me 
    dSudeste      = elem (i,j) $ olhaSudeste oe me
    dSudoeste     = elem (i,j) $ olhaSudoeste oe me 
    mNorte        = elem (i,j) $ moveJENorte mea me
    mSul          = elem (i,j) $ moveJESul mea me
    mEste         = elem (i,j) $ moveJEEste mea me
    mOeste        = elem (i,j) $ moveJEOeste mea me
    mNordeste     = elem (i,j) $ moveJENordeste mea me
    mNoroeste     = elem (i,j) $ moveJENoroeste mea me
    mSudeste      = elem (i,j) $ moveJESudeste mea me
    mSudoeste     = elem (i,j) $ moveJESudoeste mea me
    viva          = elem (i,j) $ minhocasVivas me
    morta         = elem (i,j) $ minhocasMortas me

-- | Função que devolve a posição das minhocas vivas
minhocasVivas :: [Minhoca] -> [Posicao]
minhocasVivas [] = []
minhocasVivas (m:ms) = case vidaMinhoca m of
    Morta  -> minhocasVivas ms
    Viva _ -> pm : minhocasVivas ms
        where Just pm = posicaoMinhoca m

-- | Função que devolve a posição das minhocas mortas
minhocasMortas :: [Minhoca] -> [Posicao]
minhocasMortas [] = []
minhocasMortas (m:ms) = if posicaoMinhoca m == Nothing then minhocasMortas ms else case vidaMinhoca m of
                                                                                    Morta  -> pm : minhocasMortas ms
                                                                                    Viva _ -> minhocasMortas ms
                    where Just pm = posicaoMinhoca m

-- | Função que devolve a posição da minhoca de índice 0 (Steve)
posSteve :: [Minhoca] -> Maybe Posicao
posSteve m = let s = m !! 0
             in posicaoMinhoca s

-- | Função que devolve a posição da minhoca de índice 1 (Alex)            
posAlex :: [Minhoca] -> Maybe Posicao
posAlex m = let a = m !! 1
            in posicaoMinhoca a

-- | Função que devolve a posição da minhoca de índice 2 (Notch)
posNotch :: [Minhoca] -> Maybe Posicao
posNotch m = let n = m !! 2
             in posicaoMinhoca n

-- | Função que devolve a posição da minhoca de índice 3 (Herobrine)
posHerobrine :: [Minhoca] -> Maybe Posicao
posHerobrine m = let h = m !! 3
                 in posicaoMinhoca h

-- | Função que devolve a posição das minhocas que usaram a Bazuca
usouBazuca :: [Minhoca] -> [Minhoca] -> [Posicao]
usouBazuca [] [] = []
usouBazuca (mi:mis) (mf:mfs) = 
    let bzi = bazucaMinhoca mi
        bzf = bazucaMinhoca mf
        Just pm = posicaoMinhoca mi
    in if bzi /= bzf then pm : usouBazuca mis mfs else usouBazuca mis mfs

-- | Função que devolve a posição das minhocas que usaram o Jetpack
usouJetpack :: [Minhoca] -> [Minhoca] -> [Posicao]
usouJetpack [] [] = []
usouJetpack (mi:mis) (mf:mfs) = if jpi /= jpf then if posicaoMinhoca mf == Nothing then usouJetpack mis mfs else pm : usouJetpack mis mfs else usouJetpack mis mfs
    where jpi = jetpackMinhoca mi
          jpf = jetpackMinhoca mf
          Just pm = posicaoMinhoca mi

-- | Função que devolve a posição das minhocas que usaram a Escavadora
usouEscavadora :: [Minhoca] -> [Minhoca] -> [Posicao]
usouEscavadora [] [] = []
usouEscavadora (mi:mis) (mf:mfs) = if esi /= esf then if posicaoMinhoca mf == Nothing then usouEscavadora mis mfs else pm : usouEscavadora mis mfs else usouEscavadora mis mfs
    where esi = escavadoraMinhoca mi
          esf = escavadoraMinhoca mf
          Just pm = posicaoMinhoca mi

-- | Função que devolve a posição das minhocas que usaram a Dinamite
usouDinamite :: [Minhoca] -> [Minhoca] -> [Posicao]
usouDinamite [] [] = []
usouDinamite (mi:mis) (mf:mfs) =
    let dmi = dinamiteMinhoca mi
        dmf = dinamiteMinhoca mf
        Just pm = posicaoMinhoca mi
    in if dmi /= dmf then pm : usouDinamite mis mfs else usouDinamite mis mfs

-- | Função que devolve a posição das minhocas que usaram a Mina
usouMina :: [Minhoca] -> [Minhoca] -> [Posicao]
usouMina [] [] = []
usouMina (mi:mis) (mf:mfs) =
    let mni = minaMinhoca mi
        mnf = minaMinhoca mf
        Just pm = posicaoMinhoca mi
    in if mni /= mnf then pm : usouMina mis mfs else usouMina mis mfs

-- | Função generalizada que devolve a posição dass minhocas que dispararam numa direção dada
olhaDir :: Direcao -> [Objeto] -> [Minhoca] -> [Posicao]
olhaDir _ [] _ = []
olhaDir d (o:os) m
    | eBarril o = resto
    | dd == d && md == 0 = if posSteve m == Nothing then resto else st : resto
    | dd == d && md == 1 = if posAlex m == Nothing then resto else ax : resto
    | dd == d && md == 2 = if posNotch m == Nothing then resto else nt : resto
    | dd == d && md == 3 = if posHerobrine m == Nothing then resto else hb : resto
    | otherwise = olhaDir d os m
  where 
    resto = olhaDir d os m
    dd = direcaoDisparo o
    pd = posicaoDisparo o
    pa = posicaoAnterior pd dd
    md = donoDisparo o
    Just st = posSteve m
    Just ax = posAlex m
    Just nt = posNotch m
    Just hb = posHerobrine m

-- Direções específicas
olhaNorte    = olhaDir Norte
olhaSul      = olhaDir Sul
olhaEste     = olhaDir Este
olhaOeste    = olhaDir Oeste
olhaNordeste = olhaDir Nordeste
olhaNoroeste = olhaDir Noroeste
olhaSudeste  = olhaDir Sudeste
olhaSudoeste = olhaDir Sudoeste

-- | Função generalizada que devolve a posição dass minhocas que se moveram numa direção dada
moveJEDir :: Direcao -> [Minhoca] -> [Minhoca] -> [Posicao]
moveJEDir _ [] [] = [] 
moveJEDir d (mi:mis) (mf:mfs)
 | posicaoMinhoca mi == Nothing = moveJEDir d mis mfs
 | pmf == posSupos = pmf : moveJEDir d mis mfs
 | otherwise = moveJEDir d mis mfs 
    where Just pmi = posicaoMinhoca mi
          Just pmf = posicaoMinhoca mf
          posSupos = movePosicao d pmi

-- Direções específicas
moveJENorte    = moveJEDir Norte
moveJESul      = moveJEDir Sul
moveJEEste     = moveJEDir Este
moveJEOeste    = moveJEDir Oeste
moveJENordeste = moveJEDir Nordeste
moveJENoroeste = moveJEDir Noroeste
moveJESudeste  = moveJEDir Sudeste
moveJESudoeste = moveJEDir Sudoeste

-- | Função responsável por desenhar os objetos num estado do Gloss
desenhaObjeto :: Estado -> Estado -> TexturasO -> Int -> Int -> Frame   
desenhaObjeto e ea textO i j
 | haObj == Nothing = if not (explosaoTerra (i,j) e ea) || elem (i,j) (explosaoMinhoca (minhocasEstado ea) (minhocasEstado e)) then dano else absolute blank -- Se não existe objeto, ou desenha o dano sofrido nessa posição (de existir) ou não desenha nada
 
-- Sprites da dinamite em todas as direções e com os ticks que tem 
 | norte    && tDnZero = Frames [nDina, zero]
 | sul      && tDnZero = Frames [sDina, zero]
 | este     && tDnZero = Frames [eDina, zero]
 | oeste    && tDnZero = Frames [oDina, zero]
 | nordeste && tDnZero = Frames [neDina, zero]
 | noroeste && tDnZero = Frames [noDina, zero]
 | sudeste  && tDnZero = Frames [seDina, zero]
 | sudoeste && tDnZero = Frames [soDina, zero]
 | norte    && tDnUm = Frames [nDina, um]
 | sul      && tDnUm = Frames [sDina, um]
 | este     && tDnUm = Frames [eDina, um]
 | oeste    && tDnUm = Frames [oDina, um]
 | nordeste && tDnUm = Frames [neDina, um]
 | noroeste && tDnUm = Frames [noDina, um]
 | sudeste  && tDnUm = Frames [seDina, um]
 | sudoeste && tDnUm = Frames [soDina, um]
 | norte    && tDnDois = Frames [nDina, dois]
 | sul      && tDnDois = Frames [sDina, dois]
 | este     && tDnDois = Frames [eDina, dois]
 | oeste    && tDnDois = Frames [oDina, dois]
 | nordeste && tDnDois = Frames [neDina, dois]
 | noroeste && tDnDois = Frames [noDina, dois]
 | sudeste  && tDnDois = Frames [seDina, dois]
 | sudoeste && tDnDois = Frames [soDina, dois]
 | norte    && tDnTres = Frames [nDina, tres]
 | sul      && tDnTres = Frames [sDina, tres]
 | este     && tDnTres = Frames [eDina, tres]
 | oeste    && tDnTres = Frames [oDina, tres]
 | nordeste && tDnTres = Frames [neDina, tres]
 | noroeste && tDnTres = Frames [noDina, tres]
 | sudeste  && tDnTres = Frames [seDina, tres]
 | sudoeste && tDnTres = Frames [soDina, tres]
 | norte    && tDnQuatro = Frames [nDina, quatro]
 | sul      && tDnQuatro = Frames [sDina, quatro]
 | este     && tDnQuatro = Frames [eDina, quatro]
 | oeste    && tDnQuatro = Frames [oDina, quatro]
 | nordeste && tDnQuatro = Frames [neDina, quatro]
 | noroeste && tDnQuatro = Frames [noDina, quatro]
 | sudeste  && tDnQuatro = Frames [seDina, quatro]
 | sudoeste && tDnQuatro = Frames [soDina, quatro]

-- Sprites da mina com os ticks que tem
 | sMina && tMinaZero    = Frames [mnSteve, zero]
 | sMina && tMinaUm      = Frames [mnSteve, um]
 | sMina && tMinaDois    = Frames [mnSteve, dois]
 | sMina && tMinaNothing = mnSteve
 | aMina && tMinaZero    = Frames [mnAlex, zero]
 | aMina && tMinaUm      = Frames [mnAlex, um]
 | aMina && tMinaDois    = Frames [mnAlex, dois]
 | aMina && tMinaNothing = mnAlex
 | nMina && tMinaZero    = Frames [mnNotch, zero]
 | nMina && tMinaUm      = Frames [mnNotch, um]
 | nMina && tMinaDois    = Frames [mnNotch, dois]
 | nMina && tMinaNothing = mnNotch
 | hMina && tMinaZero    = Frames [mnHerobrine, zero]
 | hMina && tMinaUm      = Frames [mnHerobrine, um]
 | hMina && tMinaDois    = Frames [mnHerobrine, dois]
 | hMina && tMinaNothing = mnHerobrine
 | barrilexp = bdest -- Barril que explode
 | barrilNExp= bndest -- Barril que não explode
 | otherwise = im

-- Chamamento dos sprites nas texturas na __Main__ 
            where obj              = objetosEstado e
                  haObj            = objetoNaPosicao (i,j) obj
                  Just o           = haObj
                  nome             = nomeDoObjeto o
                  Just im          = lookup nome textO
                  Just dano        = lookup "Dano" textO
                  Just nDina       = lookup "nDina" textO
                  Just sDina       = lookup "sDina" textO
                  Just eDina       = lookup "eDina" textO
                  Just oDina       = lookup "oDina" textO
                  Just neDina      = lookup "neDina" textO
                  Just noDina      = lookup "noDina" textO
                  Just seDina      = lookup "seDina" textO
                  Just soDina      = lookup "soDina" textO
                  Just bdest       = lookup "EBarril" textO
                  Just bndest      = lookup "Barril" textO
                  Just mnSteve     = lookup "mnSteve" textO
                  Just mnAlex      = lookup "mnAlex" textO
                  Just mnNotch     = lookup "mnNotch" textO
                  Just mnHerobrine = lookup "mnHerobrine" textO
                  norte            = elem (i,j) $ dinamiteNt obj
                  sul              = elem (i,j) $ dinamiteSl obj
                  este             = elem (i,j) $ dinamiteEs obj
                  oeste            = elem (i,j) $ dinamiteOs obj
                  nordeste         = elem (i,j) $ dinamiteNe obj
                  sudeste          = elem (i,j) $ dinamiteSe obj
                  sudoeste         = elem (i,j) $ dinamiteSo obj
                  noroeste         = elem (i,j) $ dinamiteNo obj
                  tDnZero          = elem (i,j) $ tempoDinamiteZero obj
                  tDnUm            = elem (i,j) $ tempoDinamiteUm obj
                  tDnDois          = elem (i,j) $ tempoDinamiteDois obj
                  tDnTres          = elem (i,j) $ tempoDinamiteTres obj
                  tDnQuatro        = elem (i,j) $ tempoDinamiteQuatro obj
                  sMina            = elem (i,j) $ minaSteve obj
                  aMina            = elem (i,j) $ minaAlex obj
                  nMina            = elem (i,j) $ minaNotch obj 
                  hMina            = elem (i,j) $ minaHerobrine obj
                  tMinaNothing     = elem (i,j) $ tempoMinaNothing obj
                  tMinaZero        = elem (i,j) $ tempoMinaZero obj
                  tMinaUm          = elem (i,j) $ tempoMinaUm obj
                  tMinaDois        = elem (i,j) $ tempoMinaDois obj
                  zero             = Zoom 1 0.3 alignTop $ banner "0" black
                  um               = Zoom 1 0.3 alignTop $ banner "1" black
                  dois             = Zoom 1 0.3 alignTop $ banner "2" black
                  tres             = Zoom 1 0.3 alignTop $ banner "3" black
                  quatro           = Zoom 1 0.3 alignTop $ banner "4" black
                  barrilexp        = elem (i,j) $ barrilExplode obj
                  barrilNExp       = elem (i,j) $ barrilNExplode obj

-- | Função que verifica se existe um objeto numa posição
objetoNaPosicao :: Posicao -> [Objeto] -> Maybe Objeto
objetoNaPosicao _ [] = Nothing
objetoNaPosicao p (o:os) = if posicaoObjeto o == p then Just o else objetoNaPosicao p os

-- | Função que devolve a posição de um objeto
posicaoObjeto :: Objeto -> Posicao
posicaoObjeto o = if eBarril o then posicaoBarril o else posicaoDisparo o

-- | Função que devolve a string de um objeto
nomeDoObjeto :: Objeto -> String
nomeDoObjeto o = if eBarril o then "Barril" else case tipoDisparo o of
                                                      Dinamite   -> "Dinamite"
                                                      Jetpack    -> "Jetpack"
                                                      Escavadora -> "Escavadora"
                                                      Bazuca     -> "Bazuca" 
                                                      Mina       -> "Mina" 

-- | Função que verifica se aconteceu uma explosão numa dada posição
explosaoTerra :: Posicao -> Estado -> Estado -> Bool
explosaoTerra p e ea = if pf == pi then True else False
    where mapaEAnterior = mapaEstado ea
          mapaE = mapaEstado e
          Just pi = encontraPosicaoMatriz p mapaEAnterior
          Just pf = encontraPosicaoMatriz p mapaE

-- | Função que devolve a posição das minhocas que sofreram dano de uma explosão
explosaoMinhoca :: [Minhoca] -> [Minhoca] -> [Posicao]
explosaoMinhoca [] [] = []
explosaoMinhoca (mf:mfs) (mi:mis) = if vf /= Morta && vf /= vi then if posicaoMinhoca mi == Nothing then explosaoMinhoca mfs mis else pm : explosaoMinhoca mfs mis else explosaoMinhoca mfs mis
    where vf = vidaMinhoca mf
          vi = vidaMinhoca mi
          Just pm = posicaoMinhoca mi

-- | Função generalizada que devolve as posições das dinamites numa dada direção
dinamiteDir :: Direcao -> [Objeto] -> [Posicao]
dinamiteDir _ [] = []
dinamiteDir d (o:os)
 | eBarril o = resto
 | tp /= Dinamite = resto
 | d == dd = pd : resto
 | otherwise = resto
    where resto = dinamiteDir d os
          tp = tipoDisparo o
          dd = direcaoDisparo o
          pd = posicaoDisparo o

-- Direções específicas
dinamiteNt = dinamiteDir Norte
dinamiteSl = dinamiteDir Sul
dinamiteEs = dinamiteDir Este
dinamiteOs = dinamiteDir Oeste
dinamiteNe = dinamiteDir Nordeste
dinamiteNo = dinamiteDir Noroeste
dinamiteSe = dinamiteDir Sudeste
dinamiteSo = dinamiteDir Sudoeste

-- | Função que devolve a posição das dinamites com um dado tick
tempoDinamite :: Maybe Int -> [Objeto] -> [Posicao]
tempoDinamite _ [] = []
tempoDinamite i (o:os)
 | eBarril o = resto
 | tp /= Dinamite = resto
 | id == i = pd : resto
 | otherwise = resto 
    where resto = tempoDinamite i os
          tp = tipoDisparo o
          pd = posicaoDisparo o
          id = tempoDisparo o

-- Tick específicos
tempoDinamiteZero    = tempoDinamite (Just 0)
tempoDinamiteUm      = tempoDinamite (Just 1)
tempoDinamiteDois    = tempoDinamite (Just 2)
tempoDinamiteTres    = tempoDinamite (Just 3)
tempoDinamiteQuatro  = tempoDinamite (Just 4)

-- Função que devolve as posições das minas do Steve
minaSteve :: [Objeto] -> [Posicao]
minaSteve [] = []
minaSteve (o:os) 
 | eBarril o = resto
 | tp /= Mina = resto
 | dd == 0 = pd : resto
 | otherwise = resto
    where resto = minaSteve os
          tp = tipoDisparo o
          pd = posicaoDisparo o
          dd = donoDisparo o

-- Função que devolve as posições das minas da Alex
minaAlex :: [Objeto] -> [Posicao]
minaAlex [] = []
minaAlex (o:os) 
 | eBarril o = resto
 | tp /= Mina = resto
 | dd == 1 = pd : resto
 | otherwise = resto
    where resto = minaAlex os
          tp = tipoDisparo o
          pd = posicaoDisparo o
          dd = donoDisparo o

-- Função que devolve as posições das minas do Notch
minaNotch :: [Objeto] -> [Posicao]
minaNotch [] = []
minaNotch (o:os) 
 | eBarril o = resto
 | tp /= Mina = resto
 | dd == 2 = pd : resto
 | otherwise = resto
    where resto = minaNotch os
          tp = tipoDisparo o
          pd = posicaoDisparo o
          dd = donoDisparo o

-- Função que devolve as posições das minas do Herobrine
minaHerobrine :: [Objeto] -> [Posicao]
minaHerobrine [] = []
minaHerobrine (o:os) 
 | eBarril o = resto
 | tp /= Mina = resto
 | dd == 3 = pd : resto
 | otherwise = resto
    where resto = minaHerobrine os
          tp = tipoDisparo o
          pd = posicaoDisparo o
          dd = donoDisparo o

-- | Função que devolve a posição das minas com um dado tick
tempoMina :: Maybe Int -> [Objeto] -> [Posicao]
tempoMina _ [] = []
tempoMina i (o:os)
 | eBarril o = resto
 | tp /= Mina = resto
 | id == i = pd : resto
 | otherwise = resto 
    where resto = tempoMina i os
          tp = tipoDisparo o
          pd = posicaoDisparo o
          id = tempoDisparo o

-- Ticks específicos
tempoMinaNothing = tempoMina Nothing
tempoMinaZero    = tempoMina (Just 0)
tempoMinaUm      = tempoMina (Just 1)
tempoMinaDois    = tempoMina (Just 2)

-- | Função que devolve as posições dos barris que estão prestes a explodir
barrilExplode :: [Objeto] -> [Posicao]
barrilExplode [] = []
barrilExplode (o:os)
 | eBarril o = if explodeBarril o then (posicaoBarril o) : barrilNExplode os else barrilExplode os
 | otherwise = barrilExplode os

-- | Função que devolve as posições dos barris que não estão prestes a explodir
barrilNExplode :: [Objeto] -> [Posicao]
barrilNExplode [] = []
barrilNExplode (o:os)
 | eBarril o = if explodeBarril o then barrilNExplode os else (posicaoBarril o) : barrilNExplode os
 | otherwise = barrilExplode os

-- | Função que desenha o Menu
desenhaMenu :: OpcaoMenu -> MenuImagens -> Frame
desenhaMenu Play     (p,_,_) = p
desenhaMenu Tutorial (_,t,_) = t
desenhaMenu Exit     (_,_,e) = e

-- | Função que desenha a imagem do Tutorial
desenhaTutorial :: TexturasM -> Frame
desenhaTutorial textM = let Just imgTut = lookup "imgTut" textM
                        in imgTut

-- | Função que desenhas as stats de um personagem
desenhaStats :: TexturasM -> [Minhoca] -> NumMinhoca -> Maybe TipoArma -> Int -> Int -> Frame
desenhaStats textM m nm ta i j
 | j == 0 = steveStats m nm ta textM
 | j == 1 = alexStats m nm ta textM
 | j == 2 = notchStats m nm ta textM
 | j == 3 = herobrineStats m nm ta textM

-- | Função que desenhas as stats do Steve
steveStats :: [Minhoca] -> NumMinhoca -> Maybe TipoArma -> TexturasM -> Frame
steveStats m nm ta textM
 | vds == Morta || vds == Viva 0 = Frames [gStats,sVida]
 | nm /= 0      = Frames [sStats, sVida]
 | otherwise    = case ta of 
    Nothing         -> Frames [sStatsM,sVida]
    Just Jetpack    -> Frames [sStatsJp,sVida]
    Just Escavadora -> Frames [sStatsEs,sVida]
    Just Bazuca     -> Frames [sStatsBz,sVida]
    Just Dinamite   -> Frames [sStatsDn,sVida]
    Just Mina       -> Frames [sStatsMn,sVida]
    where Just sStats   = lookup "sStats"   textM
          Just sStatsM  = lookup "sStatsM"  textM
          Just sStatsJp = lookup "sStatsJp" textM
          Just sStatsEs = lookup "sStatsEs" textM
          Just sStatsBz = lookup "sStatsBz" textM
          Just sStatsDn = lookup "sStatsDn" textM
          Just sStatsMn = lookup "sStatsMn" textM
          Just gStats   = lookup "gStats" textM
          s             = m !! 0
          vds           = vidaMinhoca s
          sVida         = vidaSteve m textM

-- | Função que devolve a imagem da vida do Steve
vidaSteve :: [Minhoca] -> TexturasM -> Frame
vidaSteve mis textM = let s  = mis !! 0
                          vs = vidaMinhoca s
                          Just v100 = lookup "v100" textM
                          Just v90  = lookup "v90"  textM
                          Just v80  = lookup "v80"  textM
                          Just v70  = lookup "v70"  textM
                          Just v60  = lookup "v60"  textM
                          Just v50  = lookup "v50"  textM
                          Just v40  = lookup "v40"  textM
                          Just v30  = lookup "v30"  textM
                          Just v20  = lookup "v20"  textM
                          Just v10  = lookup "v10"  textM
                          Just v0   = lookup "v0"   textM
                in case vs of 
                    Viva 100 -> v100
                    Viva 90  -> v90
                    Viva 80  -> v80
                    Viva 70  -> v70
                    Viva 60  -> v60
                    Viva 50  -> v50
                    Viva 40  -> v40
                    Viva 30  -> v30
                    Viva 20  -> v20
                    Viva 10  -> v10
                    otherwise-> v0

-- | Função que desenhas as stats da Alex
alexStats :: [Minhoca] -> NumMinhoca -> Maybe TipoArma -> TexturasM -> Frame
alexStats m nm ta textM 
 | vda == Morta || vda == Viva 0 = Frames [gStats, aVida]
 | nm /= 1 = Frames [aStats, aVida]
 | otherwise = case ta of 
    Nothing         -> Frames [aStatsM, aVida]
    Just Jetpack    -> Frames [aStatsJp, aVida]
    Just Escavadora -> Frames [aStatsEs, aVida]
    Just Bazuca     -> Frames [aStatsBz, aVida]
    Just Dinamite   -> Frames [aStatsDn, aVida]
    Just Mina       -> Frames [aStatsMn, aVida]
    where Just aStats   = lookup "aStats" textM
          Just aStatsM  = lookup "aStatsM" textM
          Just aStatsJp = lookup "aStatsJp" textM
          Just aStatsEs = lookup "aStatsEs" textM
          Just aStatsBz = lookup "aStatsBz" textM
          Just aStatsDn = lookup "aStatsDn" textM
          Just aStatsMn = lookup "aStatsMn" textM
          Just gStats   = lookup "gStats" textM
          a             = m !! 1
          vda           = vidaMinhoca a
          aVida         = vidaAlex m textM

-- | Função que devolve a imagem da vida da Alex
vidaAlex :: [Minhoca] -> TexturasM -> Frame
vidaAlex mis textM = let  a  = mis !! 1
                          va = vidaMinhoca a
                          Just v100 = lookup "v100" textM
                          Just v90  = lookup "v90"  textM
                          Just v80  = lookup "v80"  textM
                          Just v70  = lookup "v70"  textM
                          Just v60  = lookup "v60"  textM
                          Just v50  = lookup "v50"  textM
                          Just v40  = lookup "v40"  textM
                          Just v30  = lookup "v30"  textM
                          Just v20  = lookup "v20"  textM
                          Just v10  = lookup "v10"  textM
                          Just v0   = lookup "v0"   textM
                in case va of 
                    Viva 100 -> v100
                    Viva 90  -> v90
                    Viva 80  -> v80
                    Viva 70  -> v70
                    Viva 60  -> v60
                    Viva 50  -> v50
                    Viva 40  -> v40
                    Viva 30  -> v30
                    Viva 20  -> v20
                    Viva 10  -> v10
                    otherwise-> v0

-- | Função que desenhas as stats do Notch
notchStats :: [Minhoca] -> NumMinhoca -> Maybe TipoArma -> TexturasM -> Frame
notchStats m nm ta textM 
 | vdn == Morta || vdn == Viva 0 = Frames [gStats,nVida]
 | nm /= 2 = Frames [nStats, nVida]
 | otherwise = case ta of 
    Nothing         -> Frames [nStatsM, nVida]
    Just Jetpack    -> Frames [nStatsJp, nVida]
    Just Escavadora -> Frames [nStatsEs, nVida]
    Just Bazuca     -> Frames [nStatsBz, nVida]
    Just Dinamite   -> Frames [nStatsDn, nVida]
    Just Mina       -> Frames [nStatsMn, nVida]
    where Just nStats   = lookup "nStats" textM
          Just nStatsM  = lookup "nStatsM" textM
          Just nStatsJp = lookup "nStatsJp" textM
          Just nStatsEs = lookup "nStatsEs" textM
          Just nStatsBz = lookup "nStatsBz" textM
          Just nStatsDn = lookup "nStatsDn" textM
          Just nStatsMn = lookup "nStatsMn" textM
          Just gStats   = lookup "gStats" textM
          n             = m !! 2
          vdn           = vidaMinhoca n
          nVida         = vidaNotch m textM

-- | Função que devolve a imagem da vida do Notch
vidaNotch :: [Minhoca] -> TexturasM -> Frame
vidaNotch mis textM = let n  = mis !! 2
                          vn = vidaMinhoca n
                          Just v100 = lookup "v100" textM
                          Just v90  = lookup "v90"  textM
                          Just v80  = lookup "v80"  textM
                          Just v70  = lookup "v70"  textM
                          Just v60  = lookup "v60"  textM
                          Just v50  = lookup "v50"  textM
                          Just v40  = lookup "v40"  textM
                          Just v30  = lookup "v30"  textM
                          Just v20  = lookup "v20"  textM
                          Just v10  = lookup "v10"  textM
                          Just v0   = lookup "v0"   textM
                in case vn of 
                    Viva 100 -> v100
                    Viva 90  -> v90
                    Viva 80  -> v80
                    Viva 70  -> v70
                    Viva 60  -> v60
                    Viva 50  -> v50
                    Viva 40  -> v40
                    Viva 30  -> v30
                    Viva 20  -> v20
                    Viva 10  -> v10
                    otherwise-> v0

-- | Função que desenhas as stats do Herobrine
herobrineStats :: [Minhoca] -> NumMinhoca -> Maybe TipoArma -> TexturasM -> Frame
herobrineStats m nm ta textM
 | vdh == Morta || vdh == Viva 0 = Frames [gStats,hVida] 
 | nm /= 3 = Frames [hStats, hVida]
 | otherwise = case ta of 
    Nothing         -> Frames [hStatsM, hVida]
    Just Jetpack    -> Frames [hStatsJp, hVida]
    Just Escavadora -> Frames [hStatsEs, hVida]
    Just Bazuca     -> Frames [hStatsBz, hVida]
    Just Dinamite   -> Frames [hStatsDn, hVida]
    Just Mina       -> Frames [hStatsMn, hVida]
    where Just hStats   = lookup "hStats" textM
          Just hStatsM  = lookup "hStatsM" textM
          Just hStatsJp = lookup "hStatsJp" textM
          Just hStatsEs = lookup "hStatsEs" textM
          Just hStatsBz = lookup "hStatsBz" textM
          Just hStatsDn = lookup "hStatsDn" textM
          Just hStatsMn = lookup "hStatsMn" textM
          Just gStats   = lookup "gStats" textM
          h             = m !! 3
          vdh           = vidaMinhoca h
          hVida         = vidaHerobrine m textM

-- | Função que devolve a imagem da vida do Herobrine
vidaHerobrine :: [Minhoca] -> TexturasM -> Frame
vidaHerobrine mis textM = let h  = mis !! 3
                              vh = vidaMinhoca h
                              Just v100 = lookup "v100" textM
                              Just v90  = lookup "v90"  textM
                              Just v80  = lookup "v80"  textM
                              Just v70  = lookup "v70"  textM
                              Just v60  = lookup "v60"  textM
                              Just v50  = lookup "v50"  textM
                              Just v40  = lookup "v40"  textM
                              Just v30  = lookup "v30"  textM
                              Just v20  = lookup "v20"  textM
                              Just v10  = lookup "v10"  textM
                              Just v0   = lookup "v0"   textM
                in case vh of 
                    Viva 100 -> v100
                    Viva 90  -> v90
                    Viva 80  -> v80
                    Viva 70  -> v70
                    Viva 60  -> v60
                    Viva 50  -> v50
                    Viva 40  -> v40
                    Viva 30  -> v30
                    Viva 20  -> v20
                    Viva 10  -> v10
                    otherwise-> v0

-- Estado inicial
estadoInicial = Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Ar,Terra,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Pedra]
        ,[Pedra,Terra,Terra,Terra,Ar,Ar,Pedra,Terra,Agua,Agua,Terra,Terra,Pedra,Ar,Ar,Terra,Terra,Terra,Terra,Terra]
        ,[Agua,Agua,Agua,Agua,Ar,Ar,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Ar,Ar,Pedra,Terra,Pedra,Terra,Pedra]
        ]
    , objetosEstado =
        [Barril {posicaoBarril = (4,12), explodeBarril = False}
        ,Barril {posicaoBarril = (1,9), explodeBarril = False}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (3,1), vidaMinhoca = Viva 100, jetpackMinhoca = 5, escavadoraMinhoca = 5, bazucaMinhoca = 5, minaMinhoca = 5, dinamiteMinhoca = 5}
        ,Minhoca {posicaoMinhoca = Just (4,6), vidaMinhoca = Viva 100, jetpackMinhoca = 5, escavadoraMinhoca = 5, bazucaMinhoca = 5, minaMinhoca = 5, dinamiteMinhoca = 5}
        ,Minhoca {posicaoMinhoca = Just (4,10), vidaMinhoca = Viva 100, jetpackMinhoca = 5, escavadoraMinhoca = 5, bazucaMinhoca = 5, minaMinhoca = 5, dinamiteMinhoca = 5}
        ,Minhoca {posicaoMinhoca = Just (3,19), vidaMinhoca = Viva 100, jetpackMinhoca = 5, escavadoraMinhoca = 5, bazucaMinhoca = 5, minaMinhoca = 5, dinamiteMinhoca = 5}
        ]
    }
