module Desenhar where

import Graphics.Gloss.Relative

import Worms

import Labs2025

import Tarefa0_geral (encontraPosicaoMatriz)

import Tarefa0_2025 (posicoesMinhocas)

-- | Função que desenha o estado do jogo no Gloss.
desenha :: Worms -> Frame
desenha w = desenhaEstado (texturas w) (estado w) 

desenhaEstado :: Texturas -> Estado -> Frame
desenhaEstado text e = slots && Frames 
            where
            (m:ms) = mapaEstado e
            colunas = length m
            linhas = length (m:ms)
            slots = grid colunas linhas (desenhaTerreno e text)
        


desenhaTerreno :: Estado -> Texturas -> Int -> Int -> Frame
desenhaTerreno e text i j = t' 
            where Just t = encontraPosicaoMatriz (i,j) (mapaEstado e)
                  Just t' = lookup t text

desenhaMinhoca :: Estado -> Frame -> Frame 
desenhaMinhoca e textM = m'
            where m = posicoesMinhocas (minhocasEstado e) 
                
                
estadoInicial = Estado
    { mapaEstado =
        [[Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Terra,Terra,Terra]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra]
        ,[Agua,Agua,Agua,Pedra,Terra,Terra,Terra,Terra,Terra,Terra]
        ,[Agua,Agua,Agua,Pedra,Pedra,Pedra,Terra,Terra,Terra,Terra]
        ]
    , objetosEstado =
        []
    , minhocasEstado =
        []
    }
