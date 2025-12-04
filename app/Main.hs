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

  let larguraCelula = fromIntegral (div 1920 10)
      alturaCelula = fromIntegral (div 1080 5)
      
      fAgua = fit (Just (larguraCelula, alturaCelula)) alignCenter agua
      fTerra = fit (Just (larguraCelula, alturaCelula)) alignCenter terra
      fPedra = fit (Just (larguraCelula, alturaCelula)) alignCenter pedra
      fAr = fit (Just (larguraCelula, alturaCelula)) alignCenter ar
      it = Worms {estado = estadoInicial , texturas = [(Terra,fTerra),
                                                      (Agua,fAgua),
                                                      (Pedra,fPedra),
                                                      (Ar,fAr)]}
  
  playRelative janela fundo fr it desenha reageEventos reageTempo
