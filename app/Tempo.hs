module Tempo where

import Worms

import Tarefa3

-- | Tempo em segundos.
type Segundos = Float

-- | Função que avança o tempo no estado do jogo no Gloss.
reageTempo :: Segundos -> Worms -> Worms
reageTempo t w = w {estado = avancaEstado (estado w)}
