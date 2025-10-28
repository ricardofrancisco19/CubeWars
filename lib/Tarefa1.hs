{-|
Module      : Tarefa1
Description : Validação de estados.

Módulo para a realização da Tarefa 1 de LI1\/LP1 em 2025\/26.
-}
module Tarefa1 where

import Labs2025

import Tarefa0_2025

-- | Função principal da Tarefa 1. Recebe um estado e retorna se este é válido ou não.
--- validaEstado :: Estado -> Bool
--- validaEstado e = 


-- Cada minhoca é válida, o que se verifica quando:
-- Tem uma posição válida e livre, ou opcionalmente nenhuma posição.
-- A sua posição não se encontra ocupada por um objeto de barril ou por outra minhoca.
-- Quando não tem posição ou se encontra numa posição em que o terreno é água, a minhoca tem que estar obrigatoriamente morta.
-- Quando viva, a vida da minhoca é um inteiro entre 0 e 100.
-- A quantidade de munições das diversas armas é um número inteiro maior ou igual a 0.

minhocaValida :: [Objeto] -> [Minhoca] -> Mapa -> Bool
minhocaValida [] _ _ = True
minhocaValida _ [] _ = True
minhocaValida [] [] _ = True
minhocaValida o m mapa = a3 m mapa &&  
                         b3 m o &&
                         c3 m mapa &&
                         d3 m &&
                         e3 m 
                         
a3 :: [Minhoca] -> Mapa -> Bool
a3 [] _ = True
a3 (m:ms) mapa = let Just p = posicaoMinhoca m 
                 in if (ePosicaoMapaLivre p mapa && ePosicaoMatrizValida p mapa) || posicaoMinhoca m == Nothing 
                    then a3 ms mapa
                    else False

minhocasSozinhas :: [Minhoca] -> Bool
minhocasSozinhas [] = True
minhocasSozinhas (m:ms) 
 | posicaoMinhoca m == Nothing = minhocasSozinhas ms
 | otherwise = if elem pm1 pmT == True then False else minhocasSozinhas ms  
        where Just pm1 = posicaoMinhoca m
              pmT = posicoesMinhocas (ms)

posicoesBarris :: [Objeto] -> [Posicao]
posicoesBarris [] = []
posicoesBarris (l:ls) = if eBarril l == True then posicaoBarril l : posicoesBarris ls else posicoesBarris ls

barrisSozinhos :: [Objeto] -> Bool
barrisSozinhos [] = True
barrisSozinhos (o:os) 
 | eBarril o = if elem (posicaoBarril o) (posicoesBarris os) then False else barrisSozinhos os 
 | otherwise = barrisSozinhos os

barrilSemMinhoca :: [Objeto] -> [Minhoca] -> Bool
barrilSemMinhoca [] _ = True
barrilSemMinhoca (o:os) mcs
 | eBarril o = if elem (posicaoBarril o) (posicoesMinhocas mcs) then False else barrilSemMinhoca os mcs
 | otherwise = barrilSemMinhoca os mcs

b3 :: [Minhoca] -> [Objeto] -> Bool
b3 m o = minhocasSozinhas m && barrilSemMinhoca o m

c3 :: [Minhoca] -> Mapa -> Bool
c3 [] _ = True
c3 (m:ms) mapa 
     | posicaoMinhoca m == Nothing = if vidaMinhoca m == Morta then c3 ms mapa else False
     | otherwise = if t == Agua then if vidaMinhoca m == Morta then c3 ms mapa else False else c3 ms mapa
          where Just p = posicaoMinhoca m  
                Just t = encontraPosicaoMatriz p mapa                                                

d3 :: [Minhoca] -> Bool
d3 [] = True
d3 (m:ms) = if vidaMinhoca m == Morta 
       then d3 ms
       else let (Viva n) = vidaMinhoca m 
            in n >= 0 && n <= 100 && d3 ms 
               

e3 :: [Minhoca] -> Bool
e3 [] = True
e3 (m:ms) = if jetpackMinhoca m >= 0 &&
               escavadoraMinhoca m >= 0 &&
               bazucaMinhoca m >= 0 &&
               dinamiteMinhoca m >= 0 &&
               minaMinhoca m >= 0 
            then e3 ms
            else False

m = Minhoca 
    { posicaoMinhoca = Just (0,0)
    , vidaMinhoca = Morta
    , jetpackMinhoca = 1
    , escavadoraMinhoca = 0
    , bazucaMinhoca = 2
    , minaMinhoca = 1
    , dinamiteMinhoca = 1 }

mp = 
     [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Agua,Agua,Agua,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra]
        ,[Agua,Agua,Agua,Terra,Terra,Terra,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra]
        ,[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra]
        ]

e = Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Agua,Agua,Agua,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra]
        ,[Agua,Agua,Agua,Terra,Terra,Terra,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra]
        ,[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra]
        ]
    , objetosEstado =
        [Barril {posicaoBarril = (7,6), explodeBarril = False}
        ,Barril {posicaoBarril = (8,11), explodeBarril = False}
        ,Disparo {posicaoDisparo = (6,8), direcaoDisparo = Oeste, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0}
        ,Disparo {posicaoDisparo = (6,3), direcaoDisparo = Norte, tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 0}
        ,Disparo {posicaoDisparo = (4,11), direcaoDisparo = Norte, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 1}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (5,17), vidaMinhoca = Viva 100, jetpackMinhoca = 60, escavadoraMinhoca = 0, bazucaMinhoca = 0, minaMinhoca = 1, dinamiteMinhoca = 1}
        ,Minhoca {posicaoMinhoca = Just (8,14), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }












