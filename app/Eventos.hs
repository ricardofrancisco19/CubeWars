module Eventos where

import Graphics.Gloss.Relative

import Worms

import Labs2025

import Tarefa2

-- | Função que altera o estado do jogo no Gloss.
reageEventos :: Event -> Worms -> Worms
reageEventos (EventKey (SpecialKey KeyUp)    Down _ _) w = w {estado = efetuaJogada 0 (Move Norte) (estado w)}
reageEventos (EventKey (SpecialKey KeyDown)  Down _ _) w = w {estado = efetuaJogada 0 (Move Sul) (estado w)}
reageEventos (EventKey (SpecialKey KeyLeft)  Down _ _) w = w {estado = efetuaJogada 0 (Move Oeste) (estado w)}
reageEventos (EventKey (SpecialKey KeyRight) Down _ _) w = w {estado = efetuaJogada 0 (Move Este) (estado w)}
reageEventos _ w = w

tecla :: Event -> [Key]
tecla Nothing = []
tecla (Just ((EventKey a Down _ _))) = [a]




