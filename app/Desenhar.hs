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
<<<<<<< HEAD
desenha w = case tela w of
             Menu op -> desenhaMenu op (menuImagens w)
             Jogo -> if validaEstado (estado w) then desenhaEstado (terrenos w) (personagens w) (minSelect w) (arma w) (objetos w) (estado w) else (absolute blank)
=======
desenha w
 | tela w == Menu = solid red
 | tela w == Jogo = if validaEstado (estado w) then desenhaEstado (terrenos w) (personagens w) (minSelect w) (arma w) (objetos w) (estado w) (estadoA w) else (absolute blank)
>>>>>>> 6ade73cc6153c97335c867cf3a498b178dfb1e3a

desenhaEstado :: TexturasT -> TexturasP -> NumMinhoca -> Maybe TipoArma -> TexturasO -> Estado -> Estado -> Frame
desenhaEstado textT textP nm ta textO e ea = Frames [terrenos,personagens,objetos,a,b]
            where
            (m:ms) = mapaEstado e
            colunas = length m
            linhas = length (m:ms)
            terrenos = grid colunas linhas (desenhaMapa e textT)
            personagens = grid colunas linhas (desenhaMinhoca e textP ea)
            objetos = grid colunas linhas (desenhaObjeto e textO)
            a = Zoom 0.5 0.5 alignCenter $ banner (show nm) black
            b = Zoom 0.5 0.5 alignCenter $ banner (show ta) red
        
desenhaMapa :: Estado -> TexturasT -> Int -> Int -> Frame
desenhaMapa e textT i j = t'
            where Just t = encontraPosicaoMatriz (i,j) (mapaEstado e)
                  Just t' = lookup t textT

desenhaMinhoca :: Estado -> TexturasP -> Estado -> Int -> Int -> Frame 
desenhaMinhoca e textP ea i j 
 | elem (i,j) $ usouBazuca (minhocasEstado e) (minhocasEstado ea) = sBz
 | elem (i,j) $ minhocasVivas (minhocasEstado e) = steve
 | elem (i,j) $ minhocasMortas (minhocasEstado e) = grave
 | otherwise = absolute blank
    where
    Just steve = lookup "SVivo" textP
    Just grave = lookup "Morto" textP
    Just sBz   = lookup "SBz" textP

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

desenhaObjeto :: Estado -> TexturasO -> Int -> Int -> Frame
desenhaObjeto e textO i j = if haObj == Nothing then absolute blank else im
            where haObj = objetoNaPosicao (i,j) (objetosEstado e)
                  Just o = haObj
                  nome = nomeDoObjeto o
                  Just im = lookup nome textO

objetoNaPosicao :: Posicao -> [Objeto] -> Maybe Objeto
objetoNaPosicao _ [] = Nothing
objetoNaPosicao p (o:os) = if posicaoObjeto o == p then Just o else objetoNaPosicao p os

posicaoObjeto :: Objeto -> Posicao
posicaoObjeto o = if eBarril o then posicaoBarril o else posicaoDisparo o

nomeDoObjeto :: Objeto -> String
nomeDoObjeto o = if eBarril o then "Barril" else case tipoDisparo o of 
                                                      Jetpack    -> "Jetpack"
                                                      Escavadora -> "Escavadora"
<<<<<<< HEAD
                                                      Bazuca -> "Bazuca" 
                                                      Mina -> "Mina" 
                                                      Dinamite -> "Dinamite"

desenhaMenu :: OpcaoMenu -> MenuImagens -> Frame
desenhaMenu Play     (p,_,_) = p
desenhaMenu Tutorial (_,t,_) = t
desenhaMenu Exit     (_,_,e) = e
=======
                                                      Bazuca     -> "Bazuca" 
                                                      Mina       -> "Mina" 
                                                      Dinamite   -> "Dinamite"
>>>>>>> 6ade73cc6153c97335c867cf3a498b178dfb1e3a
       
estadoInicial = Estado
    { mapaEstado =
        [[Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Terra,Terra,Terra]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra]
        ,[Agua,Agua,Agua,Pedra,Ar,Ar,Terra,Terra,Terra,Terra]
        ,[Agua,Agua,Agua,Pedra,Pedra,Ar,Terra,Terra,Terra,Terra]
        ]
    , objetosEstado =
        []
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,4), vidaMinhoca = Morta, jetpackMinhoca = 50, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ,Minhoca {posicaoMinhoca = Just (3,4), vidaMinhoca = Viva 100, jetpackMinhoca = 50, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }   
