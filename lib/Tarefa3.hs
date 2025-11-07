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

avancaBarril :: Estado -> NumObjeto -> Objeto -> Either Objeto Danos
avancaBarril e i o
 | eBarril o = if explodeBarril o then undefined else if ePosicaoEstadoLivre pa e && ePosicaoMatrizValida pa (mapaEstado e) then Left (o {explodeBarril = True}) else Left o
    where pa = posicaoAbaixo (posicaoBarril o)

-- | Para uma lista de posições afetadas por uma explosão, recebe um estado e calcula o novo estado em que esses danos são aplicados.
aplicaDanos :: Danos -> Estado -> Estado
aplicaDanos ds e = undefined

danosTodos :: Objeto -> Danos
danosTodos o
 | eBarril o = undefined
 | ta == Mina = [((movePosicao Norte ta),10),
                 ((movePosicao Este ta),10),
                 ((movePosicao Sul ta),10),
                 ((movePosicao Oeste ta),10),
                 (ta,30)]
 | ta == Dinamite = undefined
 | ta == Bazuca = undefined
    where ta = tipoDisparo o
          pb = posicaoBarril o
          pd = posicaoDisparo