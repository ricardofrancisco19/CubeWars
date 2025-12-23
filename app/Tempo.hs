module Tempo where

import Worms

import Tarefa3

import Tarefa2

import Labs2025

import Graphics.Gloss.Relative

-- | Tempo em segundos.
type Segundos = Float

-- | Função que avança o tempo no estado do jogo no Gloss.
reageTempo :: Segundos -> Worms -> Worms
reageTempo t w
 | tela w == Jogo = if arma w == Nothing then w {estado = mov (teclas w) avancaTempo $ minSelect w , teclas = []} else w {estado = avancaEstado (estado w)}
 | otherwise = w
        where avancaTempo = avancaEstado (estado w)

mov :: [SpecialKey] -> Estado -> NumMinhoca -> Estado 
mov ls e n
 | elem KeyUp ls && elem KeyRight ls = efetuaJogada n (Move Nordeste) e
 | elem KeyUp ls && elem KeyLeft ls = efetuaJogada n (Move Noroeste) e
 | elem KeyDown ls && elem KeyRight ls = efetuaJogada n (Move Sudeste) e
 | elem KeyDown ls && elem KeyLeft ls = efetuaJogada n (Move Sudoeste) e
 | elem KeyUp ls = efetuaJogada n (Move Norte) e
 | elem KeyDown ls = efetuaJogada n (Move Sul) e
 | elem KeyRight ls = efetuaJogada n (Move Este) e
 | elem KeyLeft ls = efetuaJogada n (Move Oeste) e
 | otherwise = e