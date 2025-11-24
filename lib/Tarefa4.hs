{-|
Module      : Tarefa4
Description : Implementar uma tática de jogo.

Módulo para a realização da Tarefa 4 de LI1\/LP1 em 2025\/26.
-}
module Tarefa4 where

import Data.Either

import Labs2025
import Tarefa2
import Tarefa3

-- | Função principal da Tarefa 4. Dado um estado retorna uma lista de jogadas, com exatamente 100 jogadas.
tatica :: Estado -> [(NumMinhoca,Jogada)]
tatica e = reverse $ snd $ foldl avancaTatica (e,[]) [0..99]

-- | Aplica uma sequência de jogadas a um estado, avançando o tempo entre jogadas.
avancaTatica :: (Estado,[(NumMinhoca,Jogada)]) -> Ticks -> (Estado,[(NumMinhoca,Jogada)])
avancaTatica (e,js) tick = (avancaJogada j e,j:js)
    where j = jogadaTatica tick e

-- | Aplica uma jogada de uma minhoca a um estado, e avança o tempo.
avancaJogada :: (NumMinhoca,Jogada) -> Estado -> Estado
avancaJogada (i,j) e@(Estado _ objetos minhocas) = foldr aplicaDanos e'' danoss''
    where
    e'@(Estado mapa' objetos' minhocas') = efetuaJogada i j e
    minhocas'' = map (avancaMinhocaJogada e') (zip3 [0..] minhocas minhocas')
    (objetos'',danoss'') = partitionEithers $ map (avancaObjetoJogada (e' { minhocasEstado = minhocas''}) objetos) (zip [0..] objetos')
    e'' = Estado mapa' objetos'' minhocas''

-- | Avança o tempo para o estado de uma minhoca, se não efetuou a última jogada.
avancaMinhocaJogada :: Estado -> (NumMinhoca,Minhoca,Minhoca) -> Minhoca
avancaMinhocaJogada e (i,minhoca,minhoca') = if posicaoMinhoca minhoca == posicaoMinhoca minhoca'
    then avancaMinhoca e i minhoca'
    else minhoca'

-- | Avança o tempo para o estado de um objeto, se não foi criado pela última jogada.
avancaObjetoJogada :: Estado -> [Objeto] -> (NumObjeto,Objeto) -> Either Objeto Danos
avancaObjetoJogada e objetos (i,objeto') = if elem objeto' objetos
    then avancaObjeto e i objeto'
    else Left objeto'

-- | Para um número de ticks desde o início da tática, dado um estado, determina a próxima jogada.
jogadaTatica :: Ticks -> Estado -> (NumMinhoca,Jogada)
jogadaTatica t e = if mun > 0 then (0,(Dispara Bazuca Sudoeste)) else (0,(Move Nordeste))
    where (m:ms) = minhocasEstado e
          mun = bazucaMinhoca m

estadoFinal :: (Estado,[(NumMinhoca, Jogada)]) -> Ticks -> Estado
estadoFinal (e,js) tick = let (ef,l) = avancaTatica (e,js) tick
                          in ef 

pontuacao :: Estado -> Estado -> Int
pontuacao e1 e2 = if e1 == e2 then 0 else (pontMap (mapaEstado e1) (mapaEstado e2)) + (pontMinhoca (minhocasEstado e1) (minhocasEstado e2)) 

pontMap :: Mapa -> Mapa -> Int
pontMap [] [] = 0
pontMap (h:t) (l:ls) = foiDestruido h l + pontMap t ls

foiDestruido :: [Terreno] -> [Terreno] -> Int
foiDestruido [] [] = 0
foiDestruido (h:t) (l:ls) = if h==l then foiDestruido t ls else 10 + foiDestruido t ls

pontMinhoca :: [Minhoca] -> [Minhoca] -> Int
pontMinhoca [] [] = 0
pontMinhoca (h:t) (l:ls)
 | vidaMinhoca h == Morta = pontMinhoca t ls
 | vidaMinhoca h /= Morta && vidaMinhoca l == Morta = vh + pontMinhoca t ls
 | otherwise = (vh - vl) + pontMinhoca t ls
    where Viva vh = vidaMinhoca h
          Viva vl = vidaMinhoca l