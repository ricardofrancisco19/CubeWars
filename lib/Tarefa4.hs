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
 | bz >= 1 && norte            = (iViva, Dispara Bazuca Norte)
 | bz >= 1 && noroeste         = (iViva, Dispara Bazuca Noroeste)
 | bz >= 1 && nordeste         = (iViva, Dispara Bazuca Nordeste)
 | bz >= 1 && este             = (iViva, Dispara Bazuca Este)
 | bz >= 1 && oeste            = (iViva, Dispara Bazuca Oeste)
 | bz >= 1                     = (iViva, Dispara Bazuca Sul)
 | dn >= 1                     = (iViva, Dispara Dinamite Este)
 | posicaoMinhoca min /= Nothing && es >= 1 && ta /= Just Pedra = (iViva, Dispara Escavadora Sul)
 | mn >= 1                     = if minhocaAreaMina min (minhocasEstado e) then (iViva, Dispara Mina Sul) else (iViva, move)
 | otherwise                   = (iViva, move)
    where minhocas = minhocasEstado e
          iViva = minViva 0 minhocas 
          min = minhocas !! iViva
          bz = bazucaMinhoca min
          mn = minaMinhoca min
          move = moveTatica iViva e
          Just pm = posicaoMinhoca min
          norte = bazucaCaminho pm Norte e
          nordeste = bazucaCaminho pm Nordeste e
          noroeste = bazucaCaminho pm Noroeste e
          este = bazucaCaminho pm Este e
          oeste = bazucaCaminho pm Oeste e
          es = escavadoraMinhoca min
          dn = dinamiteMinhoca min
          pa = posicaoAbaixo pm
          ta = encontraPosicaoMatriz pa (mapaEstado e)

-- | Função que devolve o índice da primeira minhoca viva numa lista de minhocas
minViva :: Int -> [Minhoca] -> Int
minViva i [] = 0
minViva i (m:ms) = case vidaMinhoca m of
        Viva _ -> i
        Morta  -> minViva (i + 1) ms

-- | Função que determina uma jogada de movimento para a minhoca escolhida
-- 
-- O movimento da minhoca depende da sua posição atual no mapa:
-- A minhoca determina o canto do mapa que está mais perto de si para se mover nesse direção, caso não encontre obstáculos no caminho anda simplesmente nessa direçao, caso contrário move-se para cima nessa direção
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

-- | Função que analisa o percurso da bazuca, identificando alvos relevantes como a minhoca e o Barril 
bazucaCaminho :: Posicao -> Direcao -> Estado -> Bool
bazucaCaminho p d e = if barril || minhoca then True else if not (ePosicaoMatrizValida (proxPosicao) (mapaEstado e)) then False else bazucaCaminho (proxPosicao) d e
    where proxPosicao = movePosicao d p
          barril = elem (proxPosicao) (posicoesBarris (objetosEstado e))
          minhoca = minhocaNaPosicao (proxPosicao) (minhocasEstado e)

-- | Função auxiliar da função 'bazucaCaminho' que verifica se existe uma minhoca numa dada posicão
minhocaNaPosicao :: Posicao -> [Minhoca] -> Bool
minhocaNaPosicao _ [] = False
minhocaNaPosicao p (m:ms) = if posicaoMinhoca m == Just p then True else minhocaNaPosicao p ms

-- | Função que verifica se existe alguma minhoca à volta de outra minhoca
minhocaAreaMina :: Minhoca -> [Minhoca] -> Bool
minhocaAreaMina m mis = if posicaoMinhoca m == Nothing then False else elem norte pmis || elem sul pmis || elem este pmis || elem oeste pmis
    where Just pm = posicaoMinhoca m
          norte = movePosicao Norte pm
          sul = movePosicao Sul pm
          oeste = movePosicao Oeste pm
          este = movePosicao Este pm
          pmis = posicoesMinhocas mis