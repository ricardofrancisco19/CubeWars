module Desenhar where

import Graphics.Gloss.Relative

import Worms

import Labs2025

import Tarefa0_geral (encontraPosicaoMatriz)

import Tarefa0_2025 (posicoesMinhocas,posicoesObjetos,eBarril)

import Tarefa1 (validaEstado)

-- | Função que desenha o estado do jogo no Gloss.
desenha :: Worms -> Frame
desenha w = case tela w of
             Menu op -> desenhaMenu op (menuImagens w)
             Jogo -> if validaEstado (estado w) then desenhaEstado (terrenos w) (personagens w) (minSelect w) (arma w) (objetos w) (estado w) else (absolute blank)

desenhaEstado :: TexturasT -> TexturasP -> NumMinhoca -> Maybe TipoArma -> TexturasO -> Estado -> Frame
desenhaEstado textT textP nm ta textO e = Frames [terrenos,personagens,objetos,a,b]
            where
            (m:ms) = mapaEstado e
            colunas = length m
            linhas = length (m:ms)
            terrenos = grid colunas linhas (desenhaMapa e textT)
            personagens = grid colunas linhas (desenhaMinhoca e textP)
            objetos = grid colunas linhas (desenhaObjeto e textO)
            a = Zoom 0.5 0.5 alignCenter $ banner (show nm) black
            b = Zoom 0.5 0.5 alignCenter $ banner (show ta) red
        
desenhaMapa :: Estado -> TexturasT -> Int -> Int -> Frame
desenhaMapa e textT i j = t'
            where Just t = encontraPosicaoMatriz (i,j) (mapaEstado e)
                  Just t' = lookup t textT

desenhaMinhoca :: Estado -> TexturasP -> Int -> Int -> Frame 
desenhaMinhoca e textP i j
 | elem (i,j) $ minhocasVivas (minhocasEstado e) = im
 | elem (i,j) $ minhocasMortas (minhocasEstado e) = absolute circuloVermelho
 | otherwise = absolute blank
    where
    Just im = lookup "SVivo" textP
    circulo = Circle 50
    circuloVermelho = Color red circulo

minhocasVivas :: [Minhoca] -> [Posicao]
minhocasVivas [] = []
minhocasVivas (m:ms) = case vidaMinhoca m of
    Morta  -> minhocasVivas ms
    Viva _ -> pm : minhocasVivas ms
        where Just pm = posicaoMinhoca m

minhocasMortas :: [Minhoca] -> [Posicao]
minhocasMortas [] = []
minhocasMortas (m:ms) = let Just pm = posicaoMinhoca m 
                        in case vidaMinhoca m of
                            Morta  -> pm : minhocasMortas ms
                            Viva _ -> minhocasMortas ms

--minhocaUsaArma :: Estado -> Estado -> Bool
--minhocaUsaArma ei ef = 

usouArma :: Minhoca -> Minhoca -> Maybe TipoArma
usouArma mi mf
 | jpi /= jpf = Just Jetpack 
 | esi /= esf = Just Escavadora
 | bzi /= bzf = Just Bazuca
 | dmi /= dmf = Just Dinamite
 | mni /= mnf = Just Mina
 | otherwise = Nothing
    where jpi = jetpackMinhoca mi
          esi = escavadoraMinhoca mi
          bzi = bazucaMinhoca mi
          dmi = dinamiteMinhoca mi
          mni = minaMinhoca mf
          jpf = jetpackMinhoca mf 
          esf = escavadoraMinhoca mf
          bzf = bazucaMinhoca mf
          dmf = dinamiteMinhoca mf
          mnf = minaMinhoca mf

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
                                                      Jetpack -> "Jetpack"
                                                      Escavadora -> "Escavadora"
                                                      Bazuca -> "Bazuca" 
                                                      Mina -> "Mina" 
                                                      Dinamite -> "Dinamite"

desenhaMenu :: OpcaoMenu -> MenuImagens -> Frame
desenhaMenu Play     (p,_,_) = p
desenhaMenu Tutorial (_,t,_) = t
desenhaMenu Exit     (_,_,e) = e
       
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
