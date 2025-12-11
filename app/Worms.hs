module Worms where

import Labs2025

import Graphics.Gloss.Relative

-- | Estado do jogo no Gloss.
<<<<<<< HEAD
data Worms = Worms {estado :: Estado , terrenos :: TexturasT, personagens :: TexturasP, objetos :: TexturasO, teclasPressionadas :: [Key]}
=======
data Worms = Worms {estado :: Estado , terrenos :: TexturasT, personagens :: TexturasP, objetos :: TexturasO , minSelect :: Maybe NumMinhoca, teclas :: [SpecialKey]}
>>>>>>> c34d55d304c27366b4a10de33da426edf2244706

type TexturasT = [(Terreno,Frame)]

type TexturasP = [(String,Frame)]

type TexturasO = [(String,Frame)]




