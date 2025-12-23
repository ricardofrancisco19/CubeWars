module Desenhar where

import Graphics.Gloss.Relative

import Worms

import Labs2025

import Tarefa0_geral (encontraPosicaoMatriz)

import Tarefa0_2025 (posicoesMinhocas,posicoesObjetos,eBarril)

import Tarefa1 (validaEstado)

-- | Função que desenha o estado do jogo no Gloss.
desenha :: Worms -> Frame
desenha w
 | tela w == Menu = solid red
 | tela w == Jogo = if validaEstado (estado w) then desenhaEstado (terrenos w) (personagens w) (minSelect w) (objetos w) (estado w) else (absolute blank)

desenhaEstado :: TexturasT -> TexturasP -> NumMinhoca -> TexturasO -> Estado -> Frame
desenhaEstado textT textP nm textO e = Frames [terrenos,personagens,objetos,a]
            where
            (m:ms) = mapaEstado e
            colunas = length m
            linhas = length (m:ms)
            terrenos = grid colunas linhas (desenhaMapa e textT)
            personagens = grid colunas linhas (desenhaMinhoca e textP)
            objetos = grid colunas linhas (desenhaObjeto e textO)
            a = Zoom 0.5 0.5 alignCenter $ banner (show nm) black
        
desenhaMapa :: Estado -> TexturasT -> Int -> Int -> Frame
desenhaMapa e textT i j = t'
            where Just t = encontraPosicaoMatriz (i,j) (mapaEstado e)
                  Just t' = lookup t textT

minhocaVivaNaPosicao :: Posicao -> [Minhoca] -> Bool
minhocaVivaNaPosicao _ [] = False
minhocaVivaNaPosicao p (m:ms) =
  if posicaoMinhoca m == Just p && vidaMinhoca m /= Morta
     then True
     else minhocaVivaNaPosicao p ms

desenhaMinhoca :: Estado -> TexturasP -> Int -> Int -> Frame 
desenhaMinhoca e textP i j =
  if minhocaVivaNaPosicao (i,j) (minhocasEstado e)
     then im
     else absolute blank
  where
    Just im = lookup "Minhoca" textP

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
        [Minhoca {posicaoMinhoca = Just (2,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ,Minhoca {posicaoMinhoca = Just (3,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }
