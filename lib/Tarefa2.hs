{-|
Module      : Tarefa2
Description : Efetuar jogadas.

Módulo para a realização da Tarefa 2 de LI1\/LP1 em 2025\/26.
-}
module Tarefa2 where

import Labs2025
import Tarefa1
<<<<<<< HEAD
import Tarefa0_2025 
=======
import Tarefa0_2025
>>>>>>> d50103c79c720b1528edcf39d153bca727d8e306

-- | Função principal da Tarefa 2. Recebe o índice de uma minhoca na lista de minhocas, uma jogada, um estado e retorna um novo estado em que essa minhoca efetuou essa jogada.
efetuaJogada :: NumMinhoca -> Jogada -> Estado -> Estado
efetuaJogada n j e = undefined   

<<<<<<< HEAD
estaViva :: [Minhoca] -> Bool
estaViva m = if d3 m then True else False

posicaoMovLivre :: Minhoca -> Jogada -> Estado -> Bool
posicaoMovLivre m j e = if ePosicaoEstadoLivre (movePosicao di mi) e then True else False
    where Just mi = posicaoMinhoca m
          Just di = direcaoMov j 

direcaoMov :: Jogada -> Maybe Direcao
direcaoMov (Dispara _ _) = Nothing
direcaoMov (Move d) = Just d 

numerosMinhoca :: NumMinhoca -> [Minhoca] -> Maybe Minhoca
numerosMinhoca n ms
 | n < 0 || n >= length ms = Nothing
 | otherwise = Just (ms !! n)

alteraPosicao :: NumMinhoca -> [Minhoca] -> Jogada -> [Minhoca]
alteraPosicao 0 (m:ms) (Move d) = (m {posicaoMinhoca = Just (movePosicao d pm)}) : ms
    where Just pm = posicaoMinhoca m 
alteraPosicao n (m:ms) (Move d) = m : alteraPosicao (n-1) ms (Move d)


=======
posicaoMovLivre :: Minhoca -> Jogada -> Estado -> Bool
posicaoMovLivre m j e = if ePosicaoEstadoLivre (movePosicao di mi) e then True else False
    where Just mi = posicaoMinhoca m
          Just di = direcaoMov j

direcaoMov :: Jogada -> Maybe Direcao
direcaoMov (Dispara _ _) = Nothing
direcaoMov (Move d) = Just d

alteraPosicao :: NumMinhoca -> [Minhoca] -> Jogada -> [Minhoca]
alteraPosicao 0 (m:ms) (Move d) = (m {posicaoMinhoca = Just (movePosicao d pm)}) : ms 
    where Just pm = posicaoMinhoca m 
alteraPosicao n (m:ms) (Move d) = m : alteraPosicao (n-1) ms (Move d)

mil = Minhoca {posicaoMinhoca = Just (7,14), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
>>>>>>> d50103c79c720b1528edcf39d153bca727d8e306
