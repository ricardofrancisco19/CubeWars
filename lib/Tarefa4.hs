{-|
Module      : Tarefa4
Description : Implementar uma tática de jogo.

Módulo para a realização da Tarefa 4 de LI1\/LP1 em 2025\/26.
-}
module Tarefa4 where

import Data.Either

import Labs2025
import Tarefa0_2025
import Tarefa0_geral
import Tarefa1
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
jogadaTatica t e 
  | bazucaMinhoca min >= 1 = (indiceMinViva, (Dispara Bazuca Este))
  | otherwise = (indiceMinViva, move) 
    where minhocas = minhocasEstado e
          indiceMinViva = minViva 0 minhocas 
          min = minhocas !! indiceMinViva
          move = moveTatica indiceMinViva e

minViva :: Int -> [Minhoca] -> Int
minViva i [] = 0
minViva i (m:ms) = case vidaMinhoca m of
        Viva _ -> i
        Morta  -> minViva (i + 1) ms

moveTatica :: NumMinhoca -> Estado -> Jogada
moveTatica n e
 | posicaoMinhoca m == Nothing = Move Norte
 | y <= divisao = if not (eLivreSemDisparo esq e) && ePosicaoMatrizValida esq (l:ls) then Move Noroeste else Move Oeste
 | y > divisao = if not (eLivreSemDisparo dir e) && ePosicaoMatrizValida dir (l:ls) then Move Nordeste else Move Este
    where (l:ls) = mapaEstado e
          tamanho = length l
          divisao = div tamanho 2
          Just m = nMinhoca n (minhocasEstado e)
          Just (x,y) = posicaoMinhoca m
          esq = movePosicao Oeste (x,y)
          dir = movePosicao Este (x,y)

bazucaCaminho :: Posicao -> Direcao -> Estado -> Bool
bazucaCaminho p d e = if terrenoOpaco || barril || minhoca then True else if not (ePosicaoMatrizValida (proxPosicao) (mapaEstado e)) then False else bazucaCaminho (proxPosicao) d e
    where proxPosicao = movePosicao d p
          terrenoOpaco = case encontraPosicaoMatriz (proxPosicao) (mapaEstado e) of
             Just t  -> eTerrenoOpaco t
             Nothing -> False
          barril = elem (proxPosicao) (posicoesBarris (objetosEstado e))
          minhoca = minhocaNaPosicao (proxPosicao) (minhocasEstado e)

minhocaNaPosicao :: Posicao -> [Minhoca] -> Bool
minhocaNaPosicao _ [] = False
minhocaNaPosicao p (m:ms) = if posicaoMinhoca m == Just p && vidaMinhoca m /= Morta then True else minhocaNaPosicao p ms

estadoInicial = Estado
    { mapaEstado =
        [[Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Terra,Terra,Terra]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra]
        ,[Agua,Agua,Agua,Pedra,Ar,Ar,Terra,Terra,Terra,Terra]
        ,[Agua,Agua,Agua,Pedra,Pedra,Ar,Terra,Terra,Terra,Terra]
        ]
    , objetosEstado =
        [Barril {posicaoBarril = (1,3), explodeBarril = False}]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ,Minhoca {posicaoMinhoca = Just (3,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }
