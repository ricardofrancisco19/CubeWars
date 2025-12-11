module Worms where

import Labs2025

import Graphics.Gloss.Relative

-- | Estado do jogo no Gloss.
data Worms = Worms {estado :: Estado , terrenos :: TexturasT, personagens :: TexturasP, objetos :: TexturasO, teclasPressionadas :: [Key]}

type TexturasT = [(Terreno,Frame)]

type TexturasP = [(String,Frame)]

type TexturasO = [(String,Frame)]




