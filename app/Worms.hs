module Worms where

import Labs2025

import Graphics.Gloss.Relative

-- | Estado do jogo no Gloss.
data Worms = Worms {estado      :: Estado , 
                    estadoA     :: Estado, 
                    terrenos    :: TexturasT, 
                    personagens :: TexturasP, 
                    objetos     :: TexturasO,
                    stats       :: TexturasM,
                    minSelect   :: NumMinhoca, 
                    arma        :: Maybe TipoArma, 
                    teclas      :: [SpecialKey], 
                    tela        :: Tela, 
                    menuImagens :: MenuImagens}

type TexturasT = [(Terreno,Frame)]

type TexturasP = [(String,Frame)]

type TexturasO = [(String,Frame)]

type TexturasM = [(String,Frame)]

data Tela = Menu OpcaoMenu | Jogo | TutorialM 
    deriving (Eq,Show)

type MenuImagens = (Frame, Frame, Frame)

data OpcaoMenu = Play | Tutorial | Exit
  deriving (Eq, Show)


