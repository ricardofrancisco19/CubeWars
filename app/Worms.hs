module Worms where

import Labs2025

import Graphics.Gloss.Relative

-- | Estado do jogo no Gloss.

<<<<<<< HEAD
data Worms = Worms {estado :: Estado , terrenos :: TexturasT, personagens :: TexturasP, objetos :: TexturasO , minSelect :: NumMinhoca, arma :: Maybe TipoArma , teclas :: [SpecialKey], tela :: Tela, menuImagens :: MenuImagens}
=======
data Worms = Worms {estado :: Estado , estadoA :: Estado, terrenos :: TexturasT, personagens :: TexturasP, objetos :: TexturasO , minSelect :: NumMinhoca, arma :: Maybe TipoArma , teclas :: [SpecialKey], tela :: Tela}
>>>>>>> 6ade73cc6153c97335c867cf3a498b178dfb1e3a

type TexturasT = [(Terreno,Frame)]

type TexturasP = [(String,Frame)]

type TexturasO = [(String,Frame)]

data Tela = Menu OpcaoMenu | Jogo
    deriving (Eq,Show)

type MenuImagens = (Frame, Frame, Frame)

data OpcaoMenu = Play | Tutorial | Exit
  deriving (Eq, Show)


