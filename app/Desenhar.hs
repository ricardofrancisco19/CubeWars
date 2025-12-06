module Desenhar where

import Graphics.Gloss.Relative

import Worms

import Labs2025

import Tarefa0_geral (encontraPosicaoMatriz)

import Tarefa0_2025 (posicoesMinhocas)

import Tarefa1 (validaEstado)

-- | Função que desenha o estado do jogo no Gloss.
desenha :: Worms -> Frame
desenha w = if validaEstado (estado w) then desenhaEstado (terrenos w) (personagens w) (estado w) else (absolute blank)

desenhaEstado :: TexturasT -> TexturasP -> Estado -> Frame
desenhaEstado textT textP e = Frames [terrenos,personagens]
            where
            (m:ms) = mapaEstado e
            colunas = length m
            linhas = length (m:ms)
            terrenos = grid colunas linhas (desenhaMapa e textT)
            personagens = grid colunas linhas (desenhaMinhoca e textP)
        
desenhaMapa :: Estado -> TexturasT -> Int -> Int -> Frame
desenhaMapa e textT i j = t' 
            where Just t = encontraPosicaoMatriz (i,j) (mapaEstado e)
                  Just t' = lookup t textT

desenhaMinhoca :: Estado -> TexturasP -> Int -> Int -> Frame 
desenhaMinhoca e textP i j = if elem (i,j) m' then im else (absolute blank) 
            where m' = posicoesMinhocas (minhocasEstado e)
                  Just im = lookup "Minhoca" textP
                
                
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
        [Minhoca {posicaoMinhoca = Just (2,3), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ,Minhoca {posicaoMinhoca = Just (1,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}]
    }
