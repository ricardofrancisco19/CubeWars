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

-- Sprites em Picture
  terra          <- loadBMP "assets/Terra.bmp"
  agua           <- loadBMP "assets/Agua.bmp"
  pedra          <- loadBMP "assets/pedra.bmp"
  ar             <- loadBMP "assets/ceu.bmp"
  Just dano      <- loadJuicy "assets/dano.png"
  Just bazuca    <- loadJuicy "assets/Bazuca.png"
  Just mina      <- loadJuicy "assets/Mina.png"
  Just barril    <- loadJuicy "assets/Barril.png"
  Just ebarril   <- loadJuicy "assets/EBarril.png"
  Just nDina     <- loadJuicy "assets/NDinamite.png"
  Just sDina     <- loadJuicy "assets/SDinamite.png"
  Just eDina     <- loadJuicy "assets/EsDinamite.png"
  Just oDina     <- loadJuicy "assets/ODinamite.png"
  Just neDina    <- loadJuicy "assets/NeDinamite.png"
  Just noDina    <- loadJuicy "assets/NoDinamite.png"
  Just soDina    <- loadJuicy "assets/SoDinamite.png"
  Just seDina    <- loadJuicy "assets/SeDinamite.png" 
  Just grave     <- loadJuicy "assets/Grave.png"
  Just menuPlay  <- loadJuicy "assets/MenuPlay.png"
  Just menuTutorial <- loadJuicy "assets/MenuTutorial.png"
  Just menuExit  <- loadJuicy "assets/MenuExit.png"

  Just steve     <- loadJuicy "assets/Steve.png"
  Just sBzNt     <- loadJuicy "assets/sBzNt.png"
  Just sBzSl     <- loadJuicy "assets/sBzSl.png"
  Just sBzEs     <- loadJuicy "assets/sBzEs.png"
  Just sBzOs     <- loadJuicy "assets/sBzOs.png"
  Just sBzNe     <- loadJuicy "assets/sBzNe.png"
  Just sBzNo     <- loadJuicy "assets/sBzNo.png"
  Just sBzSe     <- loadJuicy "assets/sBzSe.png"
  Just sBzSo     <- loadJuicy "assets/sBzSo.png"

  Just alex      <- loadJuicy "assets/Alex.png"
  Just aBzNt     <- loadJuicy "assets/aBzNt.png"
  Just aBzSl     <- loadJuicy "assets/aBzSl.png"
  Just aBzEs     <- loadJuicy "assets/aBzEs.png"
  Just aBzOs     <- loadJuicy "assets/aBzOs.png"
  Just aBzNe     <- loadJuicy "assets/aBzNe.png"
  Just aBzNo     <- loadJuicy "assets/aBzNo.png"
  Just aBzSe     <- loadJuicy "assets/aBzSe.png"
  Just aBzSo     <- loadJuicy "assets/aBzSo.png"

  Just notch     <- loadJuicy "assets/Notch.png"
  Just nBzNt     <- loadJuicy "assets/nBzNt.png"
  Just nBzSl     <- loadJuicy "assets/nBzSl.png"
  Just nBzEs     <- loadJuicy "assets/nBzEs.png"
  Just nBzOs     <- loadJuicy "assets/nBzOs.png"
  Just nBzNe     <- loadJuicy "assets/nBzNe.png"
  Just nBzNo     <- loadJuicy "assets/nBzNo.png"
  Just nBzSe     <- loadJuicy "assets/nBzSe.png"
  Just nBzSo     <- loadJuicy "assets/nBzSo.png"
  
  Just hrobrine <- loadJuicy "assets/Herobrine.png"
  Just hBzNt    <- loadJuicy "assets/hBzNt.png"
  Just hBzSl    <- loadJuicy "assets/hBzSl.png"
  Just hBzEs    <- loadJuicy "assets/hBzEs.png"
  Just hBzOs    <- loadJuicy "assets/hBzOs.png"
  Just hBzNe    <- loadJuicy "assets/hBzNe.png"
  Just hBzNo    <- loadJuicy "assets/hBzNo.png"
  Just hBzSe    <- loadJuicy "assets/hBzSe.png"
  Just hBzSo    <- loadJuicy "assets/hBzSo.png"

-- Sprites em Frame
  let fAgua     = Stretch Nothing agua
      fTerra    = Stretch Nothing terra
      fPedra    = Stretch Nothing pedra
      fAr       = Stretch Nothing ar
      fDano     = Stretch Nothing dano
      fBazuca   = fit Nothing alignCenter bazuca 
      fMina     = fit Nothing alignBottom mina
      fBarril   = Stretch Nothing barril
      fEBarril  = Stretch Nothing ebarril
      fNDina    = fit Nothing alignCenter nDina
      fSDina    = fit Nothing alignCenter sDina
      fODina    = fit Nothing alignCenter oDina
      fEDina    = fit Nothing alignCenter eDina
      fNeDina    = fit Nothing alignCenter neDina
      fNoDina    = fit Nothing alignCenter noDina
      fSeDina    = fit Nothing alignCenter seDina
      fSoDina    = fit Nothing alignCenter soDina
      fGrave    = Stretch Nothing grave

      fSteve    = Stretch Nothing steve
      fsBzNt    = Stretch Nothing sBzNt
      fsBzSl    = Stretch Nothing sBzSl
      fsBzEs    = Stretch Nothing sBzEs
      fsBzOs    = Stretch Nothing sBzOs
      fsBzNe    = Stretch Nothing sBzNe
      fsBzNo    = Stretch Nothing sBzNo
      fsBzSe    = Stretch Nothing sBzSe
      fsBzSo    = Stretch Nothing sBzSo

      fAlex     = Stretch Nothing alex
      faBzNt    = Stretch Nothing aBzNt
      faBzSl    = Stretch Nothing aBzSl
      faBzEs    = Stretch Nothing aBzEs
      faBzOs    = Stretch Nothing aBzOs
      faBzNe    = Stretch Nothing aBzNe
      faBzNo    = Stretch Nothing aBzNo
      faBzSe    = Stretch Nothing aBzSe
      faBzSo    = Stretch Nothing aBzSo

      fNotch    = Stretch Nothing notch
      fnBzNt    = Stretch Nothing nBzNt
      fnBzSl    = Stretch Nothing nBzSl
      fnBzEs    = Stretch Nothing nBzEs
      fnBzOs    = Stretch Nothing nBzOs
      fnBzNe    = Stretch Nothing nBzNe
      fnBzNo    = Stretch Nothing nBzNo
      fnBzSe    = Stretch Nothing nBzSe
      fnBzSo    = Stretch Nothing nBzSo

      fHrobrine = Stretch Nothing hrobrine
      fhBzNt    = Stretch Nothing hBzNt
      fhBzSl    = Stretch Nothing hBzSl
      fhBzEs    = Stretch Nothing hBzEs
      fhBzOs    = Stretch Nothing hBzOs
      fhBzNe    = Stretch Nothing hBzNe
      fhBzNo    = Stretch Nothing hBzNo
      fhBzSe    = Stretch Nothing hBzSe
      fhBzSo    = Stretch Nothing hBzSo
      
      fMenuPlay = Stretch Nothing menuPlay
      fMenuTutorial = Stretch Nothing menuTutorial
      fMenuExit = Stretch Nothing menuExit

      it = Worms { estado = estadoInicial

                 , estadoA = estadoInicial

                 , terrenos = [ (Terra,fTerra)
                               ,(Agua,fAgua)
                               ,(Pedra,fPedra)
                               ,(Ar,fAr)]

                 , personagens = [ ("Steve",fSteve)
                                  ,("SBzNt",fsBzNt)
                                  ,("SBzSl",fsBzSl)
                                  ,("SBzEs",fsBzEs)
                                  ,("SBzOs",fsBzOs)
                                  ,("SBzNe",fsBzNe)
                                  ,("SBzNo",fsBzNo)
                                  ,("SBzSe",fsBzSe)
                                  ,("SBzSo",fsBzSo)
                                  ,("Alex",fAlex)
                                  ,("aBzNt",faBzNt)
                                  ,("aBzSl",faBzSl)
                                  ,("aBzEs",faBzEs)
                                  ,("aBzOs",faBzOs)
                                  ,("aBzNe",faBzNe)
                                  ,("aBzNo",faBzNo)
                                  ,("aBzSe",faBzSe)
                                  ,("aBzSo",faBzSo) 
                                  ,("Notch",fNotch)
                                  ,("nBzNt",fnBzNt)
                                  ,("nBzSl",fnBzSl)
                                  ,("nBzEs",fnBzEs)
                                  ,("nBzOs",fnBzOs)
                                  ,("nBzNe",fnBzNe)
                                  ,("nBzNo",fnBzNo)
                                  ,("nBzSe",fnBzSe)
                                  ,("nBzSo",fnBzSo)
                                  ,("Herobrine",fHrobrine)
                                  ,("hBzNt",fhBzNt)
                                  ,("hBzSl",fhBzSl)
                                  ,("hBzEs",fhBzEs)
                                  ,("hBzOs",fhBzOs)
                                  ,("hBzNe",fhBzNe)
                                  ,("hBzNo",fhBzNo)
                                  ,("hBzSe",fhBzSe)
                                  ,("hBzSo",fhBzSo)
                                  ,("Morto",fGrave)]

                 , objetos = [ ("Bazuca",fBazuca)
                              ,("Mina",fMina)
                              ,("Barril",fBarril)
                              ,("EBarril",fEBarril)
                              ,("nDina",fNDina)
                              ,("sDina",fSDina)
                              ,("eDina",fEDina)
                              ,("oDina",fODina)
                              ,("neDina",fNeDina)
                              ,("seDina",fSeDina)
                              ,("soDina",fSoDina)
                              ,("noDina",fNoDina)
                              ,("Dano",fDano)]

                 , minSelect = 0

                 , arma = Nothing

                 , teclas = []

                 , tela = Menu Play

                 , menuImagens = (fMenuPlay, fMenuTutorial, fMenuExit)}
  
  playRelative janela fundo fr it desenha reageEventos reageTempo
