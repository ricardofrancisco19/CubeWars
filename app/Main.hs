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
fr = 60

-- | Função principal que invoca o Gloss para correr o jogo.
main :: IO ()
main = do
  terra <- loadBMP "Terra.bmp"
  agua <- loadBMP "Agua.bmp"
  pedra <- loadBMP "pedra.bmp"
  ar <- loadBMP "ceu.bmp"
  Just minhoca <- loadJuicy "SteveMine.png"
  jetpack <- loadBMP "Jetpack.bmp"
  Just escavadora <- loadJuicy "Escavadora.png"
  Just bazuca <- loadJuicy "Bazuca.png"
  Just mina <- loadJuicy "Mina.png"
  Just dinamite <- loadJuicy "Dinamite.png"
  Just barril <- loadJuicy "Barril.png"

  let fAgua = Stretch Nothing agua
      fTerra = Stretch Nothing terra
      fPedra = Stretch Nothing pedra
      fAr = Stretch Nothing ar
      fMinhoca = fit Nothing alignBottom minhoca
      fJetpack = fit Nothing alignRight jetpack
      fEscavadora = fit Nothing alignCenter escavadora
      fBazuca = fit Nothing alignCenter bazuca 
      fMina = fit Nothing alignBottomLeft mina
      fDinamite = fit Nothing alignBottomLeft dinamite
      fBarril = fit Nothing alignBottom barril 
      it = Worms { estado = estadoInicial 
                 , terrenos = [(Terra,fTerra),
                               (Agua,fAgua),
                               (Pedra,fPedra),
                               (Ar,fAr)]
                 , personagens = [("Minhoca",fMinhoca)]
                 , objetos = [("Jetpack",fJetpack),
                              ("Escavadora",fEscavadora),
                              ("Bazuca",fBazuca),
                              ("Mina",fMina),
                              ("Dinamite",fDinamite),
                              ("Barril",fBarril)]}
  
  playRelative janela fundo fr it desenha reageEventos reageTempo
