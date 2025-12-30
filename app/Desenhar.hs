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
             Menu op -> desenhaMenu op (menuImagens w)
             Jogo -> if validaEstado (estado w) then desenhaEstado (terrenos w) (personagens w) (minSelect w) (arma w) (objetos w) (estado w) (estadoA w) else (absolute blank)

desenhaEstado :: TexturasT -> TexturasP -> NumMinhoca -> Maybe TipoArma -> TexturasO -> Estado -> Estado -> Frame
desenhaEstado textT textP nm ta textO e ea = Frames [jogo,asta]
            where
            (m:ms) = mapaEstado e
            colunas = length m
            linhas = length (m:ms)
            terrenos = grid colunas linhas (desenhaMapa e textT)
            personagens = grid colunas linhas (desenhaMinhoca e textP ea ta)
            objetos = grid colunas linhas (desenhaObjeto e ea textO)
            jogo = Zoom 1 0.75 alignTop $ Frames [terrenos,personagens,objetos,a,b]
            asta = Zoom 1 0.25 alignBottom $ (grid 4 1 (desenhaStats nm ta)) 
            a = Zoom 0.5 0.5 alignCenter $ banner (show nm) black
            b = Zoom 0.5 0.5 alignCenter $ banner (show ta) red

desenhaStats :: NumMinhoca -> Maybe TipoArma -> Int -> Int -> Frame
desenhaStats nm ta i j
 | j == 0 = steveStats ta
 | otherwise = solidEllipsis blue

steveStats :: Maybe TipoArma -> Frame
steveStats ta = case ta of 
    Just Bazuca -> solidEllipsis red
    Just Jetpack -> solidEllipsis black
    Just Dinamite -> solidEllipsis blue
    _ -> solidEllipsis yellow

--alexStats :: Estado -> Maybe TipoArma -> Frame
--alexStats e ta =


desenhaMapa :: Estado -> TexturasT -> Int -> Int -> Frame
desenhaMapa e textT i j = t'
            where Just t = encontraPosicaoMatriz (i,j) (mapaEstado e)
                  Just t' = lookup t textT

desenhaMinhoca :: Estado -> TexturasP -> Estado -> Maybe TipoArma -> Int -> Int -> Frame 
desenhaMinhoca e textP ea ta i j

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

 | morta                  = grave -- Sprite da minhoca morta
 | viva && pSteve         = steve -- Sprite do Steve
 | viva && pAlex          = alex -- Sprite da Alex
 | viva && pNotch         = notch -- Sprite do Notch
 | viva && pHerobrine     = hb -- Sprite do Herobrine
 | otherwise = absolute blank -- Caso estejam fora do mapa não desenha nada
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
    usaMina       = elem (i,j) $ usouMina me mea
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

minhocasVivas :: [Minhoca] -> [Posicao]
minhocasVivas [] = []
minhocasVivas (m:ms) = case vidaMinhoca m of
    Morta  -> minhocasVivas ms
    Viva _ -> pm : minhocasVivas ms
        where Just pm = posicaoMinhoca m

minhocasMortas :: [Minhoca] -> [Posicao]
minhocasMortas [] = []
minhocasMortas (m:ms) = if posicaoMinhoca m == Nothing then minhocasMortas ms else case vidaMinhoca m of
                                                                                    Morta  -> pm : minhocasMortas ms
                                                                                    Viva _ -> minhocasMortas ms
                    where Just pm = posicaoMinhoca m

posSteve :: [Minhoca] -> Maybe Posicao
posSteve m = let s = m !! 0
             in posicaoMinhoca s
            
posAlex :: [Minhoca] -> Maybe Posicao
posAlex m = let a = m !! 1
            in posicaoMinhoca a


posNotch :: [Minhoca] -> Maybe Posicao
posNotch m = let n = m !! 2
             in posicaoMinhoca n

posHerobrine :: [Minhoca] -> Maybe Posicao
posHerobrine m = let h = m !! 3
                 in posicaoMinhoca h

usouBazuca :: [Minhoca] -> [Minhoca] -> [Posicao]
usouBazuca [] [] = []
usouBazuca (mi:mis) (mf:mfs) = 
    let bzi = bazucaMinhoca mi
        bzf = bazucaMinhoca mf
        Just pm = posicaoMinhoca mi
    in if bzi /= bzf then pm : usouBazuca mis mfs else usouBazuca mis mfs

usouJetpack :: [Minhoca] -> [Minhoca] -> [Posicao]
usouJetpack [] [] = []
usouJetpack (mi:mis) (mf:mfs) =
    let jpi = jetpackMinhoca mi
        jpf = jetpackMinhoca mf
        Just pm = posicaoMinhoca mi
    in if jpi /= jpf then pm : usouJetpack mis mfs else usouJetpack mis mfs

usouEscavadora :: [Minhoca] -> [Minhoca] -> [Posicao]
usouEscavadora [] [] = []
usouEscavadora (mi:mis) (mf:mfs) =
    let esi = escavadoraMinhoca mi
        esf = escavadoraMinhoca mf
        Just pm = posicaoMinhoca mi
    in if esi /= esf then pm : usouEscavadora mis mfs else usouEscavadora mis mfs

usouDinamite :: [Minhoca] -> [Minhoca] -> [Posicao]
usouDinamite [] [] = []
usouDinamite (mi:mis) (mf:mfs) =
    let dmi = dinamiteMinhoca mi
        dmf = dinamiteMinhoca mf
        Just pm = posicaoMinhoca mi
    in if dmi /= dmf then pm : usouDinamite mis mfs else usouDinamite mis mfs

usouMina :: [Minhoca] -> [Minhoca] -> [Posicao]
usouMina [] [] = []
usouMina (mi:mis) (mf:mfs) =
    let mni = minaMinhoca mi
        mnf = minaMinhoca mf
        Just pm = posicaoMinhoca mi
    in if mni /= mnf then pm : usouMina mis mfs else usouMina mis mfs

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

olhaNorte    = olhaDir Norte
olhaSul      = olhaDir Sul
olhaEste     = olhaDir Este
olhaOeste    = olhaDir Oeste
olhaNordeste = olhaDir Nordeste
olhaNoroeste = olhaDir Noroeste
olhaSudeste  = olhaDir Sudeste
olhaSudoeste = olhaDir Sudoeste

moveJEDir :: Direcao -> [Minhoca] -> [Minhoca] -> [Posicao]
moveJEDir _ [] [] = [] 
moveJEDir d (mi:mis) (mf:mfs)
 | posicaoMinhoca mi == Nothing = moveJEDir d mis mfs
 | pmf == posSupos = pmf : moveJEDir d mis mfs
 | otherwise = moveJEDir d mis mfs 
    where Just pmi = posicaoMinhoca mi
          Just pmf = posicaoMinhoca mf
          posSupos = movePosicao d pmi

moveJENorte    = moveJEDir Norte
moveJESul      = moveJEDir Sul
moveJEEste     = moveJEDir Este
moveJEOeste    = moveJEDir Oeste
moveJENordeste = moveJEDir Nordeste
moveJENoroeste = moveJEDir Noroeste
moveJESudeste  = moveJEDir Sudeste
moveJESudoeste = moveJEDir Sudoeste

desenhaObjeto :: Estado -> Estado -> TexturasO -> Int -> Int -> Frame
desenhaObjeto e ea textO i j
 | haObj == Nothing = if not (explosaoTerra (i,j) e ea) || elem (i,j) (explosaoMinhoca (minhocasEstado ea) (minhocasEstado e)) then dano else absolute blank
 | norte     = nDina
 | sul       = sDina
 | este      = eDina
 | oeste     = oDina
 | nordeste  = neDina
 | noroeste  = noDina
 | sudeste   = seDina
 | sudoeste  = soDina
 | barrilexp = bdest
 | barrilNExp= bndest
 | otherwise = im
            where obj = objetosEstado e
                  haObj = objetoNaPosicao (i,j) obj
                  Just o = haObj
                  nome = nomeDoObjeto o
                  Just im = lookup nome textO
                  Just dano = lookup "Dano" textO
                  Just nDina  = lookup "nDina" textO
                  Just sDina  = lookup "sDina" textO
                  Just eDina  = lookup "eDina" textO
                  Just oDina  = lookup "oDina" textO
                  Just neDina = lookup "neDina" textO
                  Just noDina = lookup "noDina" textO
                  Just seDina = lookup "seDina" textO
                  Just soDina = lookup "soDina" textO
                  Just bdest  = lookup "EBarril" textO
                  Just bndest = lookup "Barril" textO
                  norte = elem (i,j) $ dinamiteNt obj
                  sul = elem (i,j) $ dinamiteSl obj
                  este = elem (i,j) $ dinamiteEs obj
                  oeste = elem (i,j) $ dinamiteOs obj
                  nordeste = elem (i,j) $ dinamiteNe obj
                  sudeste = elem (i,j) $ dinamiteSe obj
                  sudoeste = elem (i,j) $ dinamiteSo obj
                  noroeste = elem (i,j) $ dinamiteNo obj
                  barrilexp = elem (i,j) $ barrilExplode obj
                  barrilNExp = elem (i,j) $ barrilNExplode obj

objetoNaPosicao :: Posicao -> [Objeto] -> Maybe Objeto
objetoNaPosicao _ [] = Nothing
objetoNaPosicao p (o:os) = if posicaoObjeto o == p then Just o else objetoNaPosicao p os

posicaoObjeto :: Objeto -> Posicao
posicaoObjeto o = if eBarril o then posicaoBarril o else posicaoDisparo o

nomeDoObjeto :: Objeto -> String
nomeDoObjeto o = if eBarril o then "Barril" else case tipoDisparo o of 
                                                      Jetpack    -> "Jetpack"
                                                      Escavadora -> "Escavadora"
                                                      Bazuca     -> "Bazuca" 
                                                      Mina       -> "Mina" 

explosaoTerra :: Posicao -> Estado -> Estado -> Bool
explosaoTerra p e ea = if pf == pi then True else False
    where mapaEAnterior = mapaEstado ea
          mapaE = mapaEstado e
          Just pi = encontraPosicaoMatriz p mapaEAnterior
          Just pf = encontraPosicaoMatriz p mapaE

explosaoMinhoca :: [Minhoca] -> [Minhoca] -> [Posicao]
explosaoMinhoca [] [] = []
explosaoMinhoca (mf:mfs) (mi:mis) = if vf /= Morta && vf /= vi then if posicaoMinhoca mi == Nothing then explosaoMinhoca mfs mis else pm : explosaoMinhoca mfs mis else explosaoMinhoca mfs mis
    where vf = vidaMinhoca mf
          vi = vidaMinhoca mi
          Just pm = posicaoMinhoca mi

dinamiteNt :: [Objeto] -> [Posicao]
dinamiteNt [] = []
dinamiteNt (o:os)
 | eBarril o = dinamiteNt os
 | tipoDisparo o == Dinamite && direcaoDisparo o == Norte = (posicaoDisparo o) : dinamiteNt os  
 | otherwise = dinamiteNt os

dinamiteSl :: [Objeto] -> [Posicao]
dinamiteSl [] = []
dinamiteSl (o:os)
    | eBarril o = dinamiteSl os
    | tipoDisparo o == Dinamite && direcaoDisparo o == Sul = (posicaoDisparo o) : dinamiteSl os
    | otherwise = dinamiteSl os

dinamiteEs :: [Objeto] -> [Posicao]
dinamiteEs [] = []
dinamiteEs (o:os)
    | eBarril o = dinamiteEs os
    | tipoDisparo o == Dinamite && direcaoDisparo o == Este = (posicaoDisparo o) : dinamiteEs os
    | otherwise = dinamiteEs os

dinamiteOs :: [Objeto] -> [Posicao]
dinamiteOs [] = []
dinamiteOs (o:os)
    | eBarril o = dinamiteOs os
    | tipoDisparo o == Dinamite && direcaoDisparo o == Oeste = (posicaoDisparo o) : dinamiteOs os
    | otherwise = dinamiteOs os

dinamiteNe :: [Objeto] -> [Posicao]
dinamiteNe [] = []
dinamiteNe (o:os)
    | eBarril o = dinamiteNe os
    | tipoDisparo o == Dinamite && direcaoDisparo o == Nordeste = (posicaoDisparo o) : dinamiteNe os
    | otherwise = dinamiteNe os

dinamiteSe :: [Objeto] -> [Posicao]
dinamiteSe [] = []
dinamiteSe (o:os)
    | eBarril o = dinamiteSe os
    | tipoDisparo o == Dinamite && direcaoDisparo o == Sudeste = (posicaoDisparo o) : dinamiteSe os
    | otherwise = dinamiteSe os

dinamiteSo :: [Objeto] -> [Posicao]
dinamiteSo [] = []
dinamiteSo (o:os)
    | eBarril o = dinamiteSo os
    | tipoDisparo o == Dinamite && direcaoDisparo o == Sudoeste = (posicaoDisparo o) : dinamiteSo os
    | otherwise = dinamiteSo os

dinamiteNo :: [Objeto] -> [Posicao]
dinamiteNo [] = []
dinamiteNo (o:os)
    | eBarril o = dinamiteNo os
    | tipoDisparo o == Dinamite && direcaoDisparo o == Noroeste = (posicaoDisparo o) : dinamiteNo os
    | otherwise = dinamiteNo os

barrilExplode :: [Objeto] -> [Posicao]
barrilExplode [] = []
barrilExplode (o:os)
 | eBarril o = if explodeBarril o then (posicaoBarril o) : barrilNExplode os else barrilExplode os
 | otherwise = barrilExplode os

barrilNExplode :: [Objeto] -> [Posicao]
barrilNExplode [] = []
barrilNExplode (o:os)
 | eBarril o = if explodeBarril o then barrilNExplode os else (posicaoBarril o) : barrilNExplode os
 | otherwise = barrilExplode os

desenhaMenu :: OpcaoMenu -> MenuImagens -> Frame
desenhaMenu Play     (p,_,_) = p
desenhaMenu Tutorial (_,t,_) = t
desenhaMenu Exit     (_,_,e) = e
    
estadoInicial = Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Pedra,Agua,Agua,Agua,Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra]
        ]
    , objetosEstado =
        [Barril {posicaoBarril = (5,2), explodeBarril = False}]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (5,0), vidaMinhoca = Viva 100, jetpackMinhoca = 50, escavadoraMinhoca = 50, bazucaMinhoca = 50, minaMinhoca = 50, dinamiteMinhoca = 50}
        ,Minhoca {posicaoMinhoca = Just (5,12), vidaMinhoca = Viva 100, jetpackMinhoca = 50, escavadoraMinhoca = 50, bazucaMinhoca = 50, minaMinhoca = 50, dinamiteMinhoca = 50}
        ,Minhoca {posicaoMinhoca = Just (5,16), vidaMinhoca = Viva 100, jetpackMinhoca = 50, escavadoraMinhoca = 50, bazucaMinhoca = 50, minaMinhoca = 50, dinamiteMinhoca = 50}
        ,Minhoca {posicaoMinhoca = Just (5,4), vidaMinhoca = Viva 100, jetpackMinhoca = 50, escavadoraMinhoca = 50, bazucaMinhoca = 50, minaMinhoca = 50, dinamiteMinhoca = 50}
        ]
    }   
