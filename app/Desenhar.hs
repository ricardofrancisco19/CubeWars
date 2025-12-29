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
            personagens = grid colunas linhas (desenhaMinhoca e textP ea)
            objetos = grid colunas linhas (desenhaObjeto e ea textO)
            jogo = Zoom 1 0.75 alignTop $ Frames [terrenos,personagens,objetos,a,b]
            asta = Zoom 1 0.25 alignBottom $ (grid 4 1 asra) 
            a = Zoom 0.5 0.5 alignCenter $ banner (show nm) black
            b = Zoom 0.5 0.5 alignCenter $ banner (show ta) red

asra :: Int -> Int -> Frame
asra i j
 | even j = solidEllipsis red
 | otherwise = solidEllipsis blue

desenhaMapa :: Estado -> TexturasT -> Int -> Int -> Frame
desenhaMapa e textT i j = t'
            where Just t = encontraPosicaoMatriz (i,j) (mapaEstado e)
                  Just t' = lookup t textT

desenhaMinhoca :: Estado -> TexturasP -> Estado -> Int -> Int -> Frame 
desenhaMinhoca e textP ea i j
--Sprites do Steve com bazuca
 | usaBazuca && dNorte && pSteve = sBzNt
 | usaBazuca && dSul && pSteve = sBzSl
 | usaBazuca && dEste && pSteve = sBzEs
 | usaBazuca && dOeste && pSteve = sBzOs
 | usaBazuca && dNordeste && pSteve = sBzNe
 | usaBazuca && dNoroeste && pSteve = sBzNo
 | usaBazuca && dSudeste && pSteve = sBzSe
 | usaBazuca && dSudoeste && pSteve = sBzSo

--Sprites da Alex com bazuca
 | usaBazuca && dNorte && pAlex = aBzNt
 | usaBazuca && dSul && pAlex = aBzSl
 | usaBazuca && dEste && pAlex = aBzEs
 | usaBazuca && dOeste && pAlex = aBzOs
 | usaBazuca && dNordeste && pAlex = aBzNe
 | usaBazuca && dNoroeste && pAlex = aBzNo
 | usaBazuca && dSudeste && pAlex = aBzSe
 | usaBazuca && dSudoeste && pAlex = aBzSo

--Sprites do Notch com bazuca
 | usaBazuca && dNorte && pNotch = nBzNt
 | usaBazuca && dSul && pNotch = nBzSl
 | usaBazuca && dEste && pNotch = nBzEs
 | usaBazuca && dOeste && pNotch = nBzOs
 | usaBazuca && dNordeste && pNotch = nBzNe
 | usaBazuca && dNoroeste && pNotch = nBzNo
 | usaBazuca && dSudeste && pNotch = nBzSe
 | usaBazuca && dSudoeste && pNotch = nBzSo

 -- Sprites do Herobrine com bazuca
 | usaBazuca && dNorte && pHerobrine = hBzNt
 | usaBazuca && dSul && pHerobrine = hBzSl
 | usaBazuca && dEste && pHerobrine = hBzEs
 | usaBazuca && dOeste && pHerobrine = hBzOs
 | usaBazuca && dNordeste && pHerobrine = hBzNe
 | usaBazuca && dNoroeste && pHerobrine = hBzNo
 | usaBazuca && dSudeste && pHerobrine = hBzSe
 | usaBazuca && dSudoeste && pHerobrine = hBzSo

 | morta                  = grave -- Sprite da minhoca morta
 | viva && pSteve         = steve -- Sprite do Steve
 | viva && pAlex          = alex -- Sprite da Alex
 | viva && pNotch         = notch -- Sprite do Notch
 | viva && pHerobrine     = hb -- Sprite do Herobrine
 | otherwise = absolute blank -- Caso estejam fora do mapa não desenha nada
    where
    Just steve = lookup "Steve" textP
    Just alex  = lookup "Alex"  textP
    Just notch = lookup "Notch" textP
    Just hb    = lookup "Herobrine" textP
    Just sBzNt = lookup "SBzNt" textP
    Just sBzSl = lookup "SBzSl" textP
    Just sBzEs = lookup "SBzEs" textP
    Just sBzOs = lookup "SBzOs" textP
    Just sBzNe = lookup "SBzNe" textP
    Just sBzNo = lookup "SBzNo" textP
    Just sBzSe = lookup "SBzSe" textP
    Just sBzSo = lookup "SBzSo" textP
    Just aBzNt = lookup "aBzNt" textP
    Just aBzSl = lookup "aBzSl" textP
    Just aBzEs = lookup "aBzEs" textP
    Just aBzOs = lookup "aBzOs" textP
    Just aBzNe = lookup "aBzNe" textP
    Just aBzNo = lookup "aBzNo" textP
    Just aBzSe = lookup "aBzSe" textP
    Just aBzSo = lookup "aBzSo" textP
    Just nBzNt = lookup "nBzNt" textP
    Just nBzSl = lookup "nBzSl" textP
    Just nBzEs = lookup "nBzEs" textP
    Just nBzOs = lookup "nBzOs" textP
    Just nBzNe = lookup "nBzNe" textP
    Just nBzNo = lookup "nBzNo" textP
    Just nBzSe = lookup "nBzSe" textP
    Just nBzSo = lookup "nBzSo" textP
    Just hBzNt  = lookup "hBzNt" textP
    Just hBzSl  = lookup "hBzSl" textP
    Just hBzEs  = lookup "hBzEs" textP
    Just hBzOs  = lookup "hBzOs" textP
    Just hBzNe  = lookup "hBzNe" textP
    Just hBzNo  = lookup "hBzNo" textP
    Just hBzSe  = lookup "hBzSe" textP
    Just hBzSo  = lookup "hBzSo" textP
    Just grave = lookup "Morto" textP
    me         = minhocasEstado e
    mea        = minhocasEstado ea
    oe         = objetosEstado e
    pSteve     = Just (i,j) == posSteve me
    pAlex      = Just (i,j) == posAlex me
    pNotch     = Just (i,j) == posNotch me
    pHerobrine = Just (i,j) == posHerobrine me
    usaBazuca  = elem (i,j) $ usouBazuca me mea
    dNorte     = elem (i,j) $ olhaNorte oe
    dSul       = elem (i,j) $ olhaSul oe
    dEste      = elem (i,j) $ olhaEste oe
    dOeste     = elem (i,j) $ olhaOeste oe
    dNordeste  = elem (i,j) $ olhaNordeste oe
    dNoroeste  = elem (i,j) $ olhaNoroeste oe
    dSudeste   = elem (i,j) $ olhaSudeste oe
    dSudoeste  = elem (i,j) $ olhaSudoeste oe
    viva       = elem (i,j) $ minhocasVivas me
    morta      = elem (i,j) $ minhocasMortas me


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

olhaNorte :: [Objeto] -> [Posicao]
olhaNorte [] = []
olhaNorte (o:os)
 | eBarril o = olhaNorte os
 | otherwise = if dd == Norte then pa : olhaNorte os else olhaNorte os
    where dd = direcaoDisparo o
          pd = posicaoDisparo o
          pa = posicaoAnterior pd dd

olhaSul :: [Objeto] -> [Posicao]
olhaSul [] = []
olhaSul (o:os)
 | eBarril o = olhaSul os
 | otherwise = if dd == Sul then pa : olhaSul os else olhaSul os
    where dd = direcaoDisparo o
          pd = posicaoDisparo o
          pa = posicaoAnterior pd dd

olhaEste :: [Objeto] -> [Posicao]
olhaEste [] = []
olhaEste (o:os)
 | eBarril o = olhaEste os
 | otherwise = if dd == Este then pa : olhaEste os else olhaEste os 
    where dd = direcaoDisparo o
          pd = posicaoDisparo o
          pa = posicaoAnterior pd dd

olhaOeste :: [Objeto] -> [Posicao]
olhaOeste [] = []
olhaOeste (o:os)
 | eBarril o = olhaOeste os
 | otherwise = if dd == Oeste then pa : olhaOeste os else olhaOeste os
    where dd = direcaoDisparo o
          pd = posicaoDisparo o
          pa = posicaoAnterior pd dd

olhaNordeste :: [Objeto] -> [Posicao]
olhaNordeste [] = []
olhaNordeste (o:os)
 | eBarril o = olhaNordeste os
 | otherwise = if dd == Nordeste then pa : olhaNordeste os else olhaNordeste os
    where dd = direcaoDisparo o
          pd = posicaoDisparo o
          pa = posicaoAnterior pd dd

olhaNoroeste :: [Objeto] -> [Posicao]
olhaNoroeste [] = []
olhaNoroeste (o:os)
 | eBarril o = olhaNoroeste os
 | otherwise = if dd == Noroeste then pa : olhaNoroeste os else olhaNoroeste os
    where dd = direcaoDisparo o
          pd = posicaoDisparo o
          pa = posicaoAnterior pd dd

olhaSudeste :: [Objeto] -> [Posicao]
olhaSudeste [] = []
olhaSudeste (o:os)
 | eBarril o = olhaSudeste os
 | otherwise = if dd == Sudeste then pa : olhaSudeste os else olhaSudeste os
    where dd = direcaoDisparo o
          pd = posicaoDisparo o
          pa = posicaoAnterior pd dd

olhaSudoeste :: [Objeto] -> [Posicao]
olhaSudoeste [] = []
olhaSudoeste (o:os)
 | eBarril o = olhaSudoeste os
 | otherwise = if dd == Sudoeste then pa : olhaSudoeste os else olhaSudoeste os
    where dd = direcaoDisparo o
          pd = posicaoDisparo o
          pa = posicaoAnterior pd dd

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
