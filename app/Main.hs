module Main where

import Graphics.Gloss.Relative
import Graphics.Gloss.Juicy 

import Desenhar
import Eventos
import Worms
import Tempo

import Labs2025

janela :: Display
janela = InWindow "Worms" (1920, 1080) (0, 0)

fundo :: Color
fundo = white

fr :: Int
fr = 2

-- | Função principal que invoca o Gloss para correr o jogo.
main :: IO ()
main = do
  terra         <- loadBMP "Terra.bmp"
  agua          <- loadBMP "Agua.bmp"
  pedra         <- loadBMP "pedra.bmp"
  ar            <- loadBMP "ceu.bmp"
  Just minhoca  <- loadJuicy "SteveMine.png"
  Just bazuca   <- loadJuicy "Bazuca.png"
  Just mina     <- loadJuicy "Mina.png"
  Just dinamite <- loadJuicy "Dinamite.png"
  Just barril <- loadJuicy "Barril.png"
  Just menuPlay <- loadJuicy "menuPlay.png"
  Just menuTutorial <- loadJuicy "menuTutorial.png"
  Just menuExit <- loadJuicy "menuExit.png"
  Just grave    <- loadJuicy "Grave.png"
  Just sBz      <- loadJuicy "SteveBazuca.png"

  let fAgua     = Stretch Nothing agua
      fTerra    = Stretch Nothing terra
      fPedra    = Stretch Nothing pedra
      fAr       = Stretch Nothing ar
      fMinhoca  = Stretch Nothing minhoca
      fBazuca   = fit Nothing alignCenter bazuca 
      fMina     = fit Nothing alignBottomLeft mina
      fDinamite = fit Nothing alignBottomLeft dinamite
      fBarril = fit Nothing alignBottom barril 
      fMenuPlay = Stretch Nothing menuPlay
      fMenuTutorial = Stretch Nothing menuTutorial
      fMenuExit = Stretch Nothing menuExit
      it = Worms { estado = estadoInicial }
      fBarril   = fit Nothing alignBottom barril
      fgrave    = Stretch Nothing grave
      fsBz      = Stretch Nothing sBz
      it = Worms { estado = estadoInicial
                 , estadoA = estadoInicial
                 , terrenos = [(Terra,fTerra),
                               (Agua,fAgua),
                               (Pedra,fPedra),
                               (Ar,fAr)]
                 , personagens = [("SVivo",fMinhoca),
                                  ("Morto",fgrave),
                                  ("SBz",fsBz)]
                 , objetos = [("Bazuca",fBazuca),
                              ("Mina",fMina),
                              ("Dinamite",fDinamite),
                              ("Barril",fBarril)]
                 , minSelect = 0
                 , arma = Nothing
                 , teclas = []
                 , tela = Menu Play
                 , menuImagens = (fMenuPlay, fMenuTutorial, fMenuExit)}
  
  playRelative janela fundo fr it desenha reageEventos reageTempo
