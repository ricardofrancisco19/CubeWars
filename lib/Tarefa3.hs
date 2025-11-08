{-|
Module      : Tarefa3
Description : Avançar tempo do jogo.

Módulo para a realização da Tarefa 3 de LI1\/LP1 em 2025\/26.
-}

module Tarefa3 where

import Data.Either

import Labs2025

import Tarefa2

import Tarefa1

import Tarefa0_2025 

type Dano = Int
type Danos = [(Posicao,Dano)]

-- | Função principal da Tarefa 3. Avanço o estado do jogo um tick.
avancaEstado :: Estado -> Estado
avancaEstado e@(Estado mapa objetos minhocas) = foldr aplicaDanos e' danoss
    where
    minhocas' = map (uncurry $ avancaMinhoca e) (zip [0..] minhocas)
    (objetos',danoss) = partitionEithers $ map (uncurry $ avancaObjeto $ e { minhocasEstado = minhocas' }) (zip [0..] objetos)
    e' = Estado mapa objetos' minhocas'

-- | Para um dado estado, dado o índice de uma minhoca na lista de minhocas e o estado dessa minhoca, retorna o novo estado da minhoca no próximo tick.
avancaMinhoca :: Estado -> NumMinhoca -> Minhoca -> Minhoca
avancaMinhoca e i m 
 | ePosicaoEstadoLivre pa e = if encontraPosicaoMatriz pa (mapaEstado e) == Nothing then mi {posicaoMinhoca = Nothing, vidaMinhoca = Morta} else if t == Agua then mi {posicaoMinhoca = Just pa, vidaMinhoca = Morta} else mi {posicaoMinhoca = Just pa}
 | otherwise = mi
    where Just mi = nMinhoca i (minhocasEstado e)
          Just pm = posicaoMinhoca mi
          pa = posicaoAbaixo pm 
          Just t = encontraPosicaoMatriz pa (mapaEstado e)

-- | Para um dado estado, dado o índice de um objeto na lista de objetos e o estado desse objeto, retorna o novo estado do objeto no próximo tick ou, caso o objeto expluda, uma lista de posições afetadas com o dano associado.
avancaObjeto :: Estado -> NumObjeto -> Objeto -> Either Objeto Danos
avancaObjeto e i o
 | eBarril o = avancaBarril e i o
 | td == Mina = avancaMina e i o
    where td = tipoDisparo o

avancaBarril :: Estado -> NumObjeto -> Objeto -> Either Objeto Danos
avancaBarril e i o = if explodeBarril o then Right (danosBarril o (mapaEstado e)) else if ePosicaoEstadoLivre pa e && ePosicaoMatrizValida pa (mapaEstado e) then Left (o {explodeBarril = True}) else Left o
    where pa = posicaoAbaixo (posicaoBarril o)

avancaMina :: Estado -> NumObjeto -> Objeto -> Either Objeto Danos
avancaMina e i o
 | tempoDisparo o == Nothing = if ativaMina 0 o ds (minhocasEstado e) (mapaEstado e) then Left (o {tempoDisparo = Just 2}) else Left o
 | td == 0 = Right (danosMina o (mapaEstado e)) 
 | otherwise = if ePosicaoEstadoLivre pa e && ePosicaoMatrizValida pa (mapaEstado e) then Left (o {posicaoDisparo = pa, direcaoDisparo = Norte, tempoDisparo = (Just (td -1))}) else Left o {direcaoDisparo = Norte, tempoDisparo = (Just (td -1))}
    where pa = posicaoAbaixo (posicaoDisparo o)
          Just td = tempoDisparo o
          ds = danosMina o (mapaEstado e)

posicoesDanos :: Danos -> [Posicao]
posicoesDanos [] = []
posicoesDanos (d:ds) = (fst d) : posicoesDanos ds

ativaMina :: Int -> Objeto -> Danos -> [Minhoca] -> Mapa -> Bool
ativaMina _ _ _ [] _ = False
ativaMina i o ds (m:ms) ma = 
    let ad = posicoesDanos (danosMina o ma)
        nm = [0..] !! i
        Just pm = posicaoMinhoca m
    in if elem pm ad then if nm == donoDisparo o then ativaMina (i+1) o ds ms ma else True else ativaMina (i+1) o ds ms ma   

emina = Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra]
        ,[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra]
        ]
    , objetosEstado =
        [Disparo {posicaoDisparo = (2,2), direcaoDisparo = Norte, tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,7), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 0, minaMinhoca = 1, dinamiteMinhoca = 9}
        ,Minhoca {posicaoMinhoca = Just (2,1), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

explode = Disparo {posicaoDisparo = (2,2), direcaoDisparo = Norte, tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 0}
mapaexplode =
        [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra]
        ,[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra]
        ]

minamis = [Minhoca {posicaoMinhoca = Just (2,7), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 0, minaMinhoca = 1, dinamiteMinhoca = 9}
        ,Minhoca {posicaoMinhoca = Just (2,1), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]

-- | Para uma lista de posições afetadas por uma explosão, recebe um estado e calcula o novo estado em que esses danos são aplicados.
aplicaDanos :: Danos -> Estado -> Estado
aplicaDanos [] e = e
aplicaDanos (d:ds) e = aplicaDanos ds eDestruido
    where eDestruido = e {mapaEstado = (destroiPosicao (fst d) (mapaEstado e))}

danosMina :: Objeto -> Mapa -> Danos
danosMina o m 
 | ePosicaoMatrizValida dm m = [((movePosicao Norte dm),10),
                                ((movePosicao Este dm),10),
                                ((movePosicao Sul dm),10),
                                ((movePosicao Oeste dm),10),
                                (dm,30)]
 | otherwise = []
    where dm = posicaoDisparo o

danosBarril :: Objeto ->  Mapa -> Danos
danosBarril o m 
 | ePosicaoMatrizValida dbr m = [((moveDirecoesPosicao [Oeste,Oeste] dbr),10),
                                ((moveDirecoesPosicao [Norte,Norte] dbr),10),
                                ((moveDirecoesPosicao [Este,Este] dbr),10),
                                ((moveDirecoesPosicao [Sul,Sul] dbr),10),
                                ((movePosicao Noroeste dbr),20),
                                ((movePosicao Nordeste dbr),20),
                                ((movePosicao Sudeste dbr),20),
                                ((movePosicao Sudoeste dbr),20),
                                ((movePosicao Oeste dbr),30),
                                ((movePosicao Norte dbr),30),
                                ((movePosicao Este dbr),30),
                                ((movePosicao Sul dbr),30),
                                (dbr,50)]
 | otherwise = []
    where dbr = posicaoBarril o

danosBazuca :: Objeto ->  Mapa -> Danos
danosBazuca o m 
 | ePosicaoMatrizValida dbz m = [((moveDirecoesPosicao [Oeste,Oeste] dbz),10),
                                ((moveDirecoesPosicao [Norte,Norte] dbz),10),
                                ((moveDirecoesPosicao [Este,Este] dbz),10),
                                ((moveDirecoesPosicao [Sul,Sul] dbz),10),
                                ((movePosicao Noroeste dbz),20),
                                ((movePosicao Nordeste dbz),20),
                                ((movePosicao Sudeste dbz),20),
                                ((movePosicao Sudoeste dbz),20),
                                ((movePosicao Oeste dbz),30),
                                ((movePosicao Norte dbz),30),
                                ((movePosicao Este dbz),30),
                                ((movePosicao Sul dbz),30),
                                (dbz,50)]
 | otherwise = []
    where dbz = posicaoDisparo o

danosDinamite :: Objeto -> Mapa -> Danos
danosDinamite o m 
 | ePosicaoMatrizValida dd m = [((moveDirecoesPosicao [Oeste,Oeste,Oeste] dd),10),
                                ((moveDirecoesPosicao [Norte,Norte,Norte] dd),10),
                                ((moveDirecoesPosicao [Este,Este,Este] dd),10),
                                ((moveDirecoesPosicao [Sul,Sul,Sul] dd),10),
                                ((moveDirecoesPosicao [Noroeste,Noroeste] dd),10),
                                ((moveDirecoesPosicao [Nordeste,Nordeste] dd),10),
                                ((moveDirecoesPosicao [Sudeste,Sudeste] dd),10),
                                ((moveDirecoesPosicao [Sudoeste,Sudoeste] dd),10),
                                ((moveDirecoesPosicao [Noroeste,Norte] dd),20),
                                ((moveDirecoesPosicao [Nordeste,Norte] dd),20),
                                ((moveDirecoesPosicao [Sudeste,Sul] dd),20),
                                ((moveDirecoesPosicao [Sudoeste,Sul] dd),20),
                                ((moveDirecoesPosicao [Noroeste,Oeste] dd),20),
                                ((moveDirecoesPosicao [Nordeste,Este] dd),20),
                                ((moveDirecoesPosicao [Sudeste,Este] dd),20),
                                ((moveDirecoesPosicao [Sudoeste,Oeste] dd),20),
                                ((moveDirecoesPosicao [Oeste,Oeste] dd),30),
                                ((moveDirecoesPosicao [Norte,Norte] dd),30),
                                ((moveDirecoesPosicao [Este,Este] dd),30),
                                ((moveDirecoesPosicao [Sul,Sul] dd),30),
                                ((movePosicao Noroeste dd),40),
                                ((movePosicao Nordeste dd),40),
                                ((movePosicao Sudeste dd),40),
                                ((movePosicao Sudoeste dd),40),
                                ((movePosicao Oeste dd),50),
                                ((movePosicao Norte dd),50),
                                ((movePosicao Este dd),50),
                                ((movePosicao Sul dd),50),
                                (dd,70)]
 | otherwise = []
    where dd = posicaoDisparo o
