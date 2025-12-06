module Main where

import Graphics.Gloss.Relative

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
  minhoca <- loadBMP "SteveMine.bmp"

  let fAgua = Stretch Nothing agua
      fTerra = Stretch Nothing terra
      fPedra = Stretch Nothing pedra
      fAr = Stretch Nothing ar
      fMinhoca = fit Nothing alignBottom minhoca
      it = Worms { estado = estadoInicial 
                 , terrenos = [(Terra,fTerra),
                               (Agua,fAgua),
                               (Pedra,fPedra),
                               (Ar,fAr)]
                 , personagens = [("Minhoca",fMinhoca)]}
  
  playRelative janela fundo fr it desenha reageEventos reageTempo
