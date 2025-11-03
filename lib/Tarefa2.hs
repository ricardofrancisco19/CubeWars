{-|
Module      : Tarefa2
Description : Efetuar jogadas.

Módulo para a realização da Tarefa 2 de LI1\/LP1 em 2025\/26.
-}
module Tarefa2 where

import Labs2025
import Tarefa1
import Tarefa0_2025 

-- | Função principal da Tarefa 2. Recebe o índice de uma minhoca na lista de minhocas, uma jogada, um estado e retorna um novo estado em que essa minhoca efetuou essa jogada.
efetuaJogada :: NumMinhoca -> Jogada -> Estado -> Estado
efetuaJogada n (Move d) e = if movValido n (Move d) e then e {minhocasEstado = alteraPosicao n (minhocasEstado e) (Move d)} else e 
efetuaJogada n (Dispara ta d) e = undefined

movValido :: NumMinhoca -> Jogada -> Estado -> Bool
movValido n (Move d) e = let Just m = nMinhoca n (minhocasEstado e)
                         in posicaoMovLivre m (Move d) e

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

nMinhoca :: NumMinhoca -> [Minhoca] -> Maybe Minhoca
nMinhoca 0 (m:ms) = Just m
nMinhoca n (m:ms) = if n > length (m:ms) - 1 then Nothing else nMinhoca (n-1) ms 

mil = Minhoca {posicaoMinhoca = Just (7,14), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
 
minhocaMovViva :: NumMinhoca -> Estado -> Bool
minhocaMovViva n e 
 | nMinhoca n (minhocasEstado e) == Nothing = False 
 | otherwise = let Just m = nMinhoca n (minhocasEstado e) 
               in if estaViva m then True else False

estaViva :: Minhoca -> Bool
estaViva m = if vidaMinhoca m == Morta 
             then False
             else let (Viva n) = vidaMinhoca m 
                  in n >= 0 && n <= 100 

