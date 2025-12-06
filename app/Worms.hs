module Worms where

import Labs2025

import Graphics.Gloss.Relative

-- | Estado do jogo no Gloss.
data Worms = Worms {estado :: Estado , texturas :: Texturas, textMinhoca :: Frame}

type Texturas = [(Terreno,Frame)]



