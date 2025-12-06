module Worms where

import Labs2025

import Graphics.Gloss.Relative

-- | Estado do jogo no Gloss.
data Worms = Worms {estado :: Estado , terrenos :: TexturasT, personagens :: TexturasP}

type TexturasT = [(Terreno,Frame)]

type TexturasP = [(String,Frame)]


