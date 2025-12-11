module Eventos where

import Graphics.Gloss.Relative

import Worms

import Labs2025

import Tarefa2

import Tarefa1

-- | Função que altera o estado do jogo no Gloss.
reageEventos :: Event -> Worms -> Worms
reageEventos (EventKey (SpecialKey k) Down _ _) w = w {teclas = (teclas w) ++ [k]}
reageEventos (EventKey (SpecialKey k) up _ _) w = w {teclas = delete k (teclas w)}
reageEventos (EventKey (Char '1') Down _ _ ) w = w {minSelect = Just iNovo}
    where Just m = minSelect w 
          iNovo = selecionaMinhoca (estado w) m
reageEventos _ w = w

<<<<<<< HEAD
tecla :: Event -> [Key]
tecla Nothing = []
tecla (Just ((EventKey a Down _ _))) = [a]




=======
delete :: Eq a => a -> [a] -> [a]
delete _ [] = []
delete a (m:ms) = if a == m then ms else m : (delete a ms)

selecionaMinhoca :: Estado -> NumMinhoca -> NumMinhoca
selecionaMinhoca e n = if iNovo > iMax then 0 else iNovo 
    where iMax = minhocaMax (minhocasEstado e)
          iNovo = n + 1 
>>>>>>> c34d55d304c27366b4a10de33da426edf2244706
