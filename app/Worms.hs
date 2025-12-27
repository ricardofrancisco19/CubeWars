module Worms where

import Labs2025

import Graphics.Gloss.Relative

-- | Estado do jogo no Gloss.

data Worms = Worms {estado :: Estado , estadoA :: Estado, terrenos :: TexturasT, personagens :: TexturasP, objetos :: TexturasO , minSelect :: NumMinhoca, arma :: Maybe TipoArma , teclas :: [SpecialKey], tela :: Tela}

type TexturasT = [(Terreno,Frame)]

type TexturasP = [(String,Frame)]

type TexturasO = [(String,Frame)]

data Tela = Menu | Jogo
    deriving (Eq,Show)


