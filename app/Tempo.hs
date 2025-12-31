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
 | tela w == Jogo = if arma w == Nothing then w {estado = mov (teclas w) avancaTempo $ minSelect w , teclas = [], estadoA = estado w} else if teclas w == [] then w {estado = avancaEstado (estado w), estadoA = estado w}  else w {estado = disparar (teclas w) (estado w) (minSelect w) armaD, estadoA = estado w}
 | otherwise = w
        where avancaTempo = avancaEstado (estado w)
              Just armaD = arma w

-- | Função que executa o movimento da minhoca consoante as teclas pressionadas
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

-- | Função que executa o disparo feito pela minhoca na direção correspondente às teclas pressionadas
disparar :: [SpecialKey] -> Estado -> NumMinhoca -> TipoArma -> Estado
disparar ls e n ta
 | elem KeyUp ls && elem KeyRight ls = efetuaJogada n (Dispara ta Nordeste) e
 | elem KeyUp ls && elem KeyLeft ls = efetuaJogada n (Dispara ta Noroeste) e
 | elem KeyDown ls && elem KeyRight ls = efetuaJogada n (Dispara ta Sudeste) e
 | elem KeyDown ls && elem KeyLeft ls = efetuaJogada n (Dispara ta Sudoeste) e
 | elem KeyUp ls = efetuaJogada n (Dispara ta Norte) e
 | elem KeyDown ls = efetuaJogada n (Dispara ta Sul) e
 | elem KeyRight ls = efetuaJogada n (Dispara ta Este) e
 | elem KeyLeft ls = efetuaJogada n (Dispara ta Oeste) e
 | otherwise = e