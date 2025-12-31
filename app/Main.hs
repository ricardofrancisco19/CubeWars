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

-- Sprites em Picture
  terra             <- loadBMP "assets/Terra.bmp"
  agua              <- loadBMP "assets/Agua.bmp"
  pedra             <- loadBMP "assets/pedra.bmp"
  ar                <- loadBMP "assets/ceu.bmp"
  Just dano         <- loadJuicy "assets/dano.png"
  Just bazuca       <- loadJuicy "assets/Bazuca.png"
  Just mnSteve      <- loadJuicy "assets/mnSteve.png"
  Just mnAlex       <- loadJuicy "assets/mnAlex.png"
  Just mnNotch      <- loadJuicy "assets/mnNotch.png"
  Just mnHerobrine  <- loadJuicy "assets/mnHerobrine.png"
  Just barril       <- loadJuicy "assets/Barril.png"
  Just ebarril      <- loadJuicy "assets/EBarril.png"
  Just nDina        <- loadJuicy "assets/NDinamite.png"
  Just sDina        <- loadJuicy "assets/SDinamite.png"
  Just eDina        <- loadJuicy "assets/EsDinamite.png"
  Just oDina        <- loadJuicy "assets/ODinamite.png"
  Just neDina       <- loadJuicy "assets/NeDinamite.png"
  Just noDina       <- loadJuicy "assets/NoDinamite.png"
  Just soDina       <- loadJuicy "assets/SoDinamite.png"
  Just seDina       <- loadJuicy "assets/SeDinamite.png" 
  Just grave        <- loadJuicy "assets/Grave.png"
  Just menuPlay     <- loadJuicy "assets/MenuPlay.png"
  Just menuTutorial <- loadJuicy "assets/MenuTutorial.png"
  Just menuExit     <- loadJuicy "assets/MenuExit.png"
  Just imgTutorial  <- loadJuicy "assets/imagemTutorial.png"

  Just steve     <- loadJuicy "assets/Steve.png"
  Just sBzNt     <- loadJuicy "assets/sBzNt.png"
  Just sBzSl     <- loadJuicy "assets/sBzSl.png"
  Just sBzEs     <- loadJuicy "assets/sBzEs.png"
  Just sBzOs     <- loadJuicy "assets/sBzOs.png"
  Just sBzNe     <- loadJuicy "assets/sBzNe.png"
  Just sBzNo     <- loadJuicy "assets/sBzNo.png"
  Just sBzSe     <- loadJuicy "assets/sBzSe.png"
  Just sBzSo     <- loadJuicy "assets/sBzSo.png"
  Just sMnNt     <- loadJuicy "assets/sMnNt.png"
  Just sMnSl     <- loadJuicy "assets/sMnSl.png"
  Just sMnEs     <- loadJuicy "assets/sMnEs.png"
  Just sMnOs     <- loadJuicy "assets/sMnOs.png"
  Just sMnNe     <- loadJuicy "assets/sMnNe.png"
  Just sMnNo     <- loadJuicy "assets/sMnNo.png"
  Just sMnSe     <- loadJuicy "assets/sMnSe.png"
  Just sMnSo     <- loadJuicy "assets/sMnSo.png"
  Just sDnEs     <- loadJuicy "assets/sDnEs.png"
  Just sDnOs     <- loadJuicy "assets/sDnOs.png"
  Just sJpNt     <- loadJuicy "assets/sJpNt.png"
  Just sJpSl     <- loadJuicy "assets/sJpSl.png"
  Just sJpEs     <- loadJuicy "assets/sJpEs.png"
  Just sJpOs     <- loadJuicy "assets/sJpOs.png"
  Just sJpNe     <- loadJuicy "assets/sJpNe.png"
  Just sJpNo     <- loadJuicy "assets/sJpNo.png"
  Just sJpSe     <- loadJuicy "assets/sJpSe.png"
  Just sJpSo     <- loadJuicy "assets/sJpSo.png"
  Just sEsEs     <- loadJuicy "assets/sEsEs.png"
  Just sEsOs     <- loadJuicy "assets/sEsOs.png"

  Just alex      <- loadJuicy "assets/Alex.png"
  Just aBzNt     <- loadJuicy "assets/aBzNt.png"
  Just aBzSl     <- loadJuicy "assets/aBzSl.png"
  Just aBzEs     <- loadJuicy "assets/aBzEs.png"
  Just aBzOs     <- loadJuicy "assets/aBzOs.png"
  Just aBzNe     <- loadJuicy "assets/aBzNe.png"
  Just aBzNo     <- loadJuicy "assets/aBzNo.png"
  Just aBzSe     <- loadJuicy "assets/aBzSe.png"
  Just aBzSo     <- loadJuicy "assets/aBzSo.png"
  Just aMnNt     <- loadJuicy "assets/aMnNt.png"
  Just aMnSl     <- loadJuicy "assets/aMnSl.png"
  Just aMnEs     <- loadJuicy "assets/aMnEs.png"
  Just aMnOs     <- loadJuicy "assets/aMnOs.png"
  Just aMnNe     <- loadJuicy "assets/aMnNe.png"
  Just aMnNo     <- loadJuicy "assets/aMnNo.png"
  Just aMnSe     <- loadJuicy "assets/aMnSe.png"
  Just aMnSo     <- loadJuicy "assets/aMnSo.png"
  Just aDnEs     <- loadJuicy "assets/aDnEs.png"
  Just aDnOs     <- loadJuicy "assets/aDnOs.png"
  Just aJpNt     <- loadJuicy "assets/aJpNt.png"
  Just aJpSl     <- loadJuicy "assets/aJpSl.png"
  Just aJpEs     <- loadJuicy "assets/aJpEs.png"
  Just aJpOs     <- loadJuicy "assets/aJpOs.png"
  Just aJpNe     <- loadJuicy "assets/aJpNe.png"
  Just aJpNo     <- loadJuicy "assets/aJpNo.png"
  Just aJpSe     <- loadJuicy "assets/aJpSe.png"
  Just aJpSo     <- loadJuicy "assets/aJpSo.png"
  Just aEsEs     <- loadJuicy "assets/aEsEs.png"
  Just aEsOs     <- loadJuicy "assets/aEsOs.png"

  Just notch     <- loadJuicy "assets/Notch.png"
  Just nBzNt     <- loadJuicy "assets/nBzNt.png"
  Just nBzSl     <- loadJuicy "assets/nBzSl.png"
  Just nBzEs     <- loadJuicy "assets/nBzEs.png"
  Just nBzOs     <- loadJuicy "assets/nBzOs.png"
  Just nBzNe     <- loadJuicy "assets/nBzNe.png"
  Just nBzNo     <- loadJuicy "assets/nBzNo.png"
  Just nBzSe     <- loadJuicy "assets/nBzSe.png"
  Just nBzSo     <- loadJuicy "assets/nBzSo.png"
  Just nMnNt     <- loadJuicy "assets/nMnNt.png"
  Just nMnSl     <- loadJuicy "assets/nMnSl.png"
  Just nMnEs     <- loadJuicy "assets/nMnEs.png"
  Just nMnOs     <- loadJuicy "assets/nMnOs.png"
  Just nMnNe     <- loadJuicy "assets/nMnNe.png"
  Just nMnNo     <- loadJuicy "assets/nMnNo.png"
  Just nMnSe     <- loadJuicy "assets/nMnSe.png"
  Just nMnSo     <- loadJuicy "assets/nMnSo.png"
  Just nDnEs     <- loadJuicy "assets/nDnEs.png"
  Just nDnOs     <- loadJuicy "assets/nDnOs.png"
  Just nJpNt     <- loadJuicy "assets/nJpNt.png"
  Just nJpSl     <- loadJuicy "assets/nJpSl.png"
  Just nJpEs     <- loadJuicy "assets/nJpEs.png"
  Just nJpOs     <- loadJuicy "assets/nJpOs.png"
  Just nJpNe     <- loadJuicy "assets/nJpNe.png"
  Just nJpNo     <- loadJuicy "assets/nJpNo.png"
  Just nJpSe     <- loadJuicy "assets/nJpSe.png"
  Just nJpSo     <- loadJuicy "assets/nJpSo.png"
  Just nEsEs     <- loadJuicy "assets/nEsEs.png"
  Just nEsOs     <- loadJuicy "assets/nEsOs.png"
  
  Just hrobrine  <- loadJuicy "assets/Herobrine.png"
  Just hBzNt     <- loadJuicy "assets/hBzNt.png"
  Just hBzSl     <- loadJuicy "assets/hBzSl.png"
  Just hBzEs     <- loadJuicy "assets/hBzEs.png"
  Just hBzOs     <- loadJuicy "assets/hBzOs.png"
  Just hBzNe     <- loadJuicy "assets/hBzNe.png"
  Just hBzNo     <- loadJuicy "assets/hBzNo.png"
  Just hBzSe     <- loadJuicy "assets/hBzSe.png"
  Just hBzSo     <- loadJuicy "assets/hBzSo.png"
  Just hMnNt     <- loadJuicy "assets/hMnNt.png"
  Just hMnSl     <- loadJuicy "assets/hMnSl.png"
  Just hMnEs     <- loadJuicy "assets/hMnEs.png"
  Just hMnOs     <- loadJuicy "assets/hMnOs.png"
  Just hMnNe     <- loadJuicy "assets/hMnNe.png"
  Just hMnNo     <- loadJuicy "assets/hMnNo.png"
  Just hMnSe     <- loadJuicy "assets/hMnSe.png"
  Just hMnSo     <- loadJuicy "assets/hMnSo.png"
  Just hDnEs     <- loadJuicy "assets/hDnEs.png"
  Just hDnOs     <- loadJuicy "assets/hDnOs.png"
  Just hJpNt     <- loadJuicy "assets/hJpNt.png"
  Just hJpSl     <- loadJuicy "assets/hJpSl.png"
  Just hJpEs     <- loadJuicy "assets/hJpEs.png"
  Just hJpOs     <- loadJuicy "assets/hJpOs.png"
  Just hJpNe     <- loadJuicy "assets/hJpNe.png"
  Just hJpNo     <- loadJuicy "assets/hJpNo.png"
  Just hJpSe     <- loadJuicy "assets/hJpSe.png"
  Just hJpSo     <- loadJuicy "assets/hJpSo.png"
  Just hEsEs     <- loadJuicy "assets/hEsEs.png"
  Just hEsOs     <- loadJuicy "assets/hEsOs.png"

  Just sStats      <- loadJuicy "assets/sStats.jpg"
  Just sStatsM     <- loadJuicy "assets/sStatsM.png"
  Just sStatsJp    <- loadJuicy "assets/sStatsJp.png"
  Just sStatsEs    <- loadJuicy "assets/sStatsEs.png"
  Just sStatsBz    <- loadJuicy "assets/sStatsBz.png"
  Just sStatsDn    <- loadJuicy "assets/sStatsDn.png"
  Just sStatsMn    <- loadJuicy "assets/sStatsMn.png"
  Just aStats      <- loadJuicy "assets/aStats.png"
  Just aStatsM     <- loadJuicy "assets/aStatsM.png"
  Just aStatsJp    <- loadJuicy "assets/aStatsJp.png"
  Just aStatsEs    <- loadJuicy "assets/aStatsEs.png"
  Just aStatsBz    <- loadJuicy "assets/aStatsBz.png"
  Just aStatsDn    <- loadJuicy "assets/aStatsDn.png"
  Just aStatsMn    <- loadJuicy "assets/aStatsMn.png"
  Just nStats      <- loadJuicy "assets/nStats.png"
  Just nStatsM     <- loadJuicy "assets/nStatsM.png"
  Just nStatsJp    <- loadJuicy "assets/nStatsJp.png"
  Just nStatsEs    <- loadJuicy "assets/nStatsEs.png"
  Just nStatsBz    <- loadJuicy "assets/nStatsBz.png"
  Just nStatsDn    <- loadJuicy "assets/nStatsDn.png"
  Just nStatsMn    <- loadJuicy "assets/nStatsMn.png"
  Just hStats      <- loadJuicy "assets/hStats.png"
  Just hStatsM     <- loadJuicy "assets/hStatsM.png"
  Just hStatsJp    <- loadJuicy "assets/hStatsJp.png"
  Just hStatsEs    <- loadJuicy "assets/hStatsEs.png"
  Just hStatsBz    <- loadJuicy "assets/hStatsBz.png"
  Just hStatsDn    <- loadJuicy "assets/hStatsDn.png"
  Just hStatsMn    <- loadJuicy "assets/hStatsMn.png"
  Just gStats      <- loadJuicy "assets/gStats.png"
  Just v100        <- loadJuicy "assets/100.png"
  Just v90         <- loadJuicy "assets/90.png"
  Just v80         <- loadJuicy "assets/80.png"
  Just v70         <- loadJuicy "assets/70.png"
  Just v60         <- loadJuicy "assets/60.png"
  Just v50         <- loadJuicy "assets/50.png"
  Just v40         <- loadJuicy "assets/40.png"
  Just v30         <- loadJuicy "assets/30.png"
  Just v20         <- loadJuicy "assets/20.png"
  Just v10         <- loadJuicy "assets/10.png"
  Just v0          <- loadJuicy "assets/0.png"

-- Sprites em Frame
  let fAgua        = Stretch Nothing agua
      fTerra       = Stretch Nothing terra
      fPedra       = Stretch Nothing pedra
      fAr          = Stretch Nothing ar
      fDano        = Stretch Nothing dano
      fBazuca      = fit Nothing alignCenter bazuca 
      fmnSteve     = fit Nothing alignBottom mnSteve
      fmnAlex      = fit Nothing alignBottom mnAlex
      fmnNotch     = fit Nothing alignBottom mnNotch
      fmnHerobrine = fit Nothing alignBottom mnHerobrine
      fBarril      = Stretch Nothing barril
      fEBarril     = Stretch Nothing ebarril
      fNDina       = fit Nothing alignCenter nDina
      fSDina       = fit Nothing alignCenter sDina
      fODina       = fit Nothing alignCenter oDina
      fEDina       = fit Nothing alignCenter eDina
      fNeDina      = fit Nothing alignCenter neDina
      fNoDina      = fit Nothing alignCenter noDina
      fSeDina      = fit Nothing alignCenter seDina
      fSoDina      = fit Nothing alignCenter soDina
      fGrave       = Stretch Nothing grave

      fSteve    = Stretch Nothing steve
      fsBzNt    = Stretch Nothing sBzNt
      fsBzSl    = Stretch Nothing sBzSl
      fsBzEs    = Stretch Nothing sBzEs
      fsBzOs    = Stretch Nothing sBzOs
      fsBzNe    = Stretch Nothing sBzNe
      fsBzNo    = Stretch Nothing sBzNo
      fsBzSe    = Stretch Nothing sBzSe
      fsBzSo    = Stretch Nothing sBzSo
      fsMnNt    = Stretch Nothing sMnNt
      fsMnSl    = Stretch Nothing sMnSl
      fsMnEs    = Stretch Nothing sMnEs
      fsMnOs    = Stretch Nothing sMnOs
      fsMnNe    = Stretch Nothing sMnNe
      fsMnNo    = Stretch Nothing sMnNo
      fsMnSe    = Stretch Nothing sMnSe
      fsMnSo    = Stretch Nothing sMnSo
      fsDnEs    = Stretch Nothing sDnEs
      fsDnOs    = Stretch Nothing sDnOs
      fsJpNt    = Stretch Nothing sJpNt
      fsJpSl    = Stretch Nothing sJpSl
      fsJpEs    = Stretch Nothing sJpEs
      fsJpOs    = Stretch Nothing sJpOs
      fsJpNe    = Stretch Nothing sJpNe
      fsJpNo    = Stretch Nothing sJpNo
      fsJpSe    = Stretch Nothing sJpSe
      fsJpSo    = Stretch Nothing sJpSo
      fsEsEs    = Stretch Nothing sEsEs
      fsEsOs    = Stretch Nothing sEsOs

      fAlex     = Stretch Nothing alex
      faBzNt    = Stretch Nothing aBzNt
      faBzSl    = Stretch Nothing aBzSl
      faBzEs    = Stretch Nothing aBzEs
      faBzOs    = Stretch Nothing aBzOs
      faBzNe    = Stretch Nothing aBzNe
      faBzNo    = Stretch Nothing aBzNo
      faBzSe    = Stretch Nothing aBzSe
      faBzSo    = Stretch Nothing aBzSo
      faMnNt    = Stretch Nothing aMnNt
      faMnSl    = Stretch Nothing aMnSl
      faMnEs    = Stretch Nothing aMnEs
      faMnOs    = Stretch Nothing aMnOs
      faMnNe    = Stretch Nothing aMnNe
      faMnNo    = Stretch Nothing aMnNo
      faMnSe    = Stretch Nothing aMnSe
      faMnSo    = Stretch Nothing aMnSo
      faDnEs    = Stretch Nothing aDnEs
      faDnOs    = Stretch Nothing aDnOs
      faJpNt    = Stretch Nothing aJpNt
      faJpSl    = Stretch Nothing aJpSl
      faJpEs    = Stretch Nothing aJpEs
      faJpOs    = Stretch Nothing aJpOs
      faJpNe    = Stretch Nothing aJpNe
      faJpNo    = Stretch Nothing aJpNo
      faJpSe    = Stretch Nothing aJpSe
      faJpSo    = Stretch Nothing aJpSo
      faEsEs    = Stretch Nothing aEsEs
      faEsOs    = Stretch Nothing aEsOs

      fNotch    = Stretch Nothing notch
      fnBzNt    = Stretch Nothing nBzNt
      fnBzSl    = Stretch Nothing nBzSl
      fnBzEs    = Stretch Nothing nBzEs
      fnBzOs    = Stretch Nothing nBzOs
      fnBzNe    = Stretch Nothing nBzNe
      fnBzNo    = Stretch Nothing nBzNo
      fnBzSe    = Stretch Nothing nBzSe
      fnBzSo    = Stretch Nothing nBzSo
      fnMnNt    = Stretch Nothing nMnNt
      fnMnSl    = Stretch Nothing nMnSl
      fnMnEs    = Stretch Nothing nMnEs
      fnMnOs    = Stretch Nothing nMnOs
      fnMnNe    = Stretch Nothing nMnNe
      fnMnNo    = Stretch Nothing nMnNo
      fnMnSe    = Stretch Nothing nMnSe
      fnMnSo    = Stretch Nothing nMnSo
      fnDnEs    = Stretch Nothing nDnEs
      fnDnOs    = Stretch Nothing nDnOs
      fnJpNt    = Stretch Nothing nJpNt
      fnJpSl    = Stretch Nothing nJpSl
      fnJpEs    = Stretch Nothing nJpEs
      fnJpOs    = Stretch Nothing nJpOs
      fnJpNe    = Stretch Nothing nJpNe
      fnJpNo    = Stretch Nothing nJpNo
      fnJpSe    = Stretch Nothing nJpSe
      fnJpSo    = Stretch Nothing nJpSo
      fnEsEs    = Stretch Nothing nEsEs
      fnEsOs    = Stretch Nothing nEsOs

      fHrobrine = Stretch Nothing hrobrine
      fhBzNt    = Stretch Nothing hBzNt
      fhBzSl    = Stretch Nothing hBzSl
      fhBzEs    = Stretch Nothing hBzEs
      fhBzOs    = Stretch Nothing hBzOs
      fhBzNe    = Stretch Nothing hBzNe
      fhBzNo    = Stretch Nothing hBzNo
      fhBzSe    = Stretch Nothing hBzSe
      fhBzSo    = Stretch Nothing hBzSo
      fhMnNt    = Stretch Nothing hMnNt
      fhMnSl    = Stretch Nothing hMnSl
      fhMnEs    = Stretch Nothing hMnEs
      fhMnOs    = Stretch Nothing hMnOs
      fhMnNe    = Stretch Nothing hMnNe
      fhMnNo    = Stretch Nothing hMnNo
      fhMnSe    = Stretch Nothing hMnSe
      fhMnSo    = Stretch Nothing hMnSo
      fhDnEs    = Stretch Nothing hDnEs
      fhDnOs    = Stretch Nothing hDnOs
      fhJpNt    = Stretch Nothing hJpNt
      fhJpSl    = Stretch Nothing hJpSl
      fhJpEs    = Stretch Nothing hJpEs
      fhJpOs    = Stretch Nothing hJpOs
      fhJpNe    = Stretch Nothing hJpNe
      fhJpNo    = Stretch Nothing hJpNo
      fhJpSe    = Stretch Nothing hJpSe
      fhJpSo    = Stretch Nothing hJpSo
      fhEsEs    = Stretch Nothing hEsEs
      fhEsOs    = Stretch Nothing hEsOs
      
      fMenuPlay = Stretch Nothing menuPlay
      fMenuTutorial = Stretch Nothing menuTutorial
      fMenuExit = Stretch Nothing menuExit
      fimgTut   = Stretch Nothing imgTutorial

      fsStats   = Stretch Nothing sStats
      fsStatsM  = Stretch Nothing sStatsM
      fsStatsJp = Stretch Nothing sStatsJp
      fsStatsEs = Stretch Nothing sStatsEs
      fsStatsBz = Stretch Nothing sStatsBz
      fsStatsDn = Stretch Nothing sStatsDn
      fsStatsMn = Stretch Nothing sStatsMn
      faStats   = Stretch Nothing aStats
      faStatsM  = Stretch Nothing aStatsM
      faStatsJp = Stretch Nothing aStatsJp
      faStatsEs = Stretch Nothing aStatsEs
      faStatsBz = Stretch Nothing aStatsBz
      faStatsDn = Stretch Nothing aStatsDn
      faStatsMn = Stretch Nothing aStatsMn
      fnStats   = Stretch Nothing nStats
      fnStatsM  = Stretch Nothing nStatsM
      fnStatsJp = Stretch Nothing nStatsJp
      fnStatsEs = Stretch Nothing nStatsEs
      fnStatsBz = Stretch Nothing nStatsBz
      fnStatsDn = Stretch Nothing nStatsDn
      fnStatsMn = Stretch Nothing nStatsMn
      fhStats   = Stretch Nothing hStats
      fhStatsM  = Stretch Nothing hStatsM
      fhStatsJp = Stretch Nothing hStatsJp
      fhStatsEs = Stretch Nothing hStatsEs
      fhStatsBz = Stretch Nothing hStatsBz
      fhStatsDn = Stretch Nothing hStatsDn
      fhStatsMn = Stretch Nothing hStatsMn
      fgStats   = Stretch Nothing gStats

      fv100     = Stretch Nothing v100
      fv90      = Stretch Nothing v90
      fv80      = Stretch Nothing v80
      fv70      = Stretch Nothing v70
      fv60      = Stretch Nothing v60
      fv50      = Stretch Nothing v50
      fv40      = Stretch Nothing v40
      fv30      = Stretch Nothing v30
      fv20      = Stretch Nothing v20
      fv10      = Stretch Nothing v10
      fv0       = Stretch Nothing v0

>>>>>>> 094eecde6ff5cd741607d00ed628699e514e4368
      it = Worms { estado = estadoInicial
                 , estadoA = estadoInicial


                 , terrenos = [ (Terra,fTerra)
                               ,(Agua,fAgua)
                               ,(Pedra,fPedra)
                               ,(Ar,fAr)]

                 , personagens = [ ("Steve",fSteve)
                                  ,("sBzNt",fsBzNt)
                                  ,("sBzSl",fsBzSl)
                                  ,("sBzEs",fsBzEs)
                                  ,("sBzOs",fsBzOs)
                                  ,("sBzNe",fsBzNe)
                                  ,("sBzNo",fsBzNo)
                                  ,("sBzSe",fsBzSe)
                                  ,("sBzSo",fsBzSo)
                                  ,("sMnNt", fsMnNt)
                                  ,("sMnSl", fsMnSl)
                                  ,("sMnEs", fsMnEs)
                                  ,("sMnOs", fsMnOs)
                                  ,("sMnNe", fsMnNe)
                                  ,("sMnNo", fsMnNo)
                                  ,("sMnSe", fsMnSe)
                                  ,("sMnSo", fsMnSo)
                                  ,("sDnEs", fsDnEs)
                                  ,("sDnOs", fsDnOs)
                                  ,("sJpNt", fsJpNt)
                                  ,("sJpSl", fsJpSl)
                                  ,("sJpEs", fsJpEs)
                                  ,("sJpOs", fsJpOs)
                                  ,("sJpNe", fsJpNe)
                                  ,("sJpNo", fsJpNo)
                                  ,("sJpSe", fsJpSe)
                                  ,("sJpSo", fsJpSo)
                                  ,("sEsEs", fsEsEs)
                                  ,("sEsOs", fsEsOs)
                                  ,("Alex",fAlex)
                                  ,("aBzNt",faBzNt)
                                  ,("aBzSl",faBzSl)
                                  ,("aBzEs",faBzEs)
                                  ,("aBzOs",faBzOs)
                                  ,("aBzNe",faBzNe)
                                  ,("aBzNo",faBzNo)
                                  ,("aBzSe",faBzSe)
                                  ,("aBzSo",faBzSo)
                                  ,("aMnNt", faMnNt)
                                  ,("aMnSl", faMnSl)
                                  ,("aMnEs", faMnEs)
                                  ,("aMnOs", faMnOs)
                                  ,("aMnNe", faMnNe)
                                  ,("aMnNo", faMnNo)
                                  ,("aMnSe", faMnSe)
                                  ,("aMnSo", faMnSo)
                                  ,("aDnEs", faDnEs)
                                  ,("aDnOs", faDnOs)
                                  ,("aJpNt", faJpNt)
                                  ,("aJpSl", faJpSl)
                                  ,("aJpEs", faJpEs)
                                  ,("aJpOs", faJpOs)
                                  ,("aJpNe", faJpNe)
                                  ,("aJpNo", faJpNo)
                                  ,("aJpSe", faJpSe)
                                  ,("aJpSo", faJpSo)
                                  ,("aEsEs", faEsEs)
                                  ,("aEsOs", faEsOs)
                                  ,("Notch",fNotch)
                                  ,("nMnNt", fnMnNt)
                                  ,("nMnSl", fnMnSl)
                                  ,("nMnEs", fnMnEs)
                                  ,("nMnOs", fnMnOs)
                                  ,("nMnNe", fnMnNe)
                                  ,("nMnNo", fnMnNo)
                                  ,("nMnSe", fnMnSe)
                                  ,("nMnSo", fnMnSo)
                                  ,("nBzNt",fnBzNt)
                                  ,("nBzSl",fnBzSl)
                                  ,("nBzEs",fnBzEs)
                                  ,("nBzOs",fnBzOs)
                                  ,("nBzNe",fnBzNe)
                                  ,("nBzNo",fnBzNo)
                                  ,("nBzSe",fnBzSe)
                                  ,("nBzSo",fnBzSo)
                                  ,("nDnEs",fnDnEs)
                                  ,("nDnOs",fnDnOs)
                                  ,("nJpNt", fnJpNt)
                                  ,("nJpSl", fnJpSl)
                                  ,("nJpEs", fnJpEs)
                                  ,("nJpOs", fnJpOs)
                                  ,("nJpNe", fnJpNe)
                                  ,("nJpNo", fnJpNo)
                                  ,("nJpSe", fnJpSe)
                                  ,("nJpSo", fnJpSo)
                                  ,("nEsEs", fnEsEs)
                                  ,("nEsOs", fnEsOs)
                                  ,("Herobrine",fHrobrine)
                                  ,("hBzNt",fhBzNt)
                                  ,("hBzSl",fhBzSl)
                                  ,("hBzEs",fhBzEs)
                                  ,("hBzOs",fhBzOs)
                                  ,("hBzNe",fhBzNe)
                                  ,("hBzNo",fhBzNo)
                                  ,("hBzSe",fhBzSe)
                                  ,("hBzSo",fhBzSo)
                                  ,("hMnNt", fhMnNt)
                                  ,("hMnSl", fhMnSl)
                                  ,("hMnEs", fhMnEs)
                                  ,("hMnOs", fhMnOs)
                                  ,("hMnNe", fhMnNe)
                                  ,("hMnNo", fhMnNo)
                                  ,("hMnSe", fhMnSe)
                                  ,("hMnSo", fhMnSo)
                                  ,("hDnEs", fhDnEs)
                                  ,("hDnOs", fhDnOs)
                                  ,("hJpNt", fhJpNt)
                                  ,("hJpSl", fhJpSl)
                                  ,("hJpEs", fhJpEs)
                                  ,("hJpOs", fhJpOs)
                                  ,("hJpNe", fhJpNe)
                                  ,("hJpNo", fhJpNo)
                                  ,("hJpSe", fhJpSe)
                                  ,("hJpSo", fhJpSo)
                                  ,("hEsEs", fhEsEs)
                                  ,("hEsOs", fhEsOs)
                                  ,("Morto",fGrave)]

                 , objetos = [ ("Bazuca",fBazuca)
                              ,("mnSteve",fmnSteve)
                              ,("mnAlex",fmnAlex)
                              ,("mnNotch",fmnNotch)
                              ,("mnHerobrine",fmnHerobrine)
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

                 , stats = [("sStats",fsStats)
                           ,("sStatsM",fsStatsM)
                           ,("sStatsJp",fsStatsJp)
                           ,("sStatsEs",fsStatsEs)
                           ,("sStatsBz",fsStatsBz)
                           ,("sStatsDn",fsStatsDn)
                           ,("sStatsMn",fsStatsMn)
                           ,("aStats",faStats)
                           ,("aStatsM",faStatsM)
                           ,("aStatsJp",faStatsJp)
                           ,("aStatsEs",faStatsEs)
                           ,("aStatsBz",faStatsBz)
                           ,("aStatsDn",faStatsDn)
                           ,("aStatsMn",faStatsMn)
                           ,("nStats",fnStats)
                           ,("nStatsM",fnStatsM)
                           ,("nStatsJp",fnStatsJp)
                           ,("nStatsEs",fnStatsEs)
                           ,("nStatsBz",fnStatsBz)
                           ,("nStatsDn",fnStatsDn)
                           ,("nStatsMn",fnStatsMn)
                           ,("hStats",fhStats)
                           ,("hStatsM",fhStatsM)
                           ,("hStatsJp",fhStatsJp)
                           ,("hStatsEs",fhStatsEs)
                           ,("hStatsBz",fhStatsBz)
                           ,("hStatsDn",fhStatsDn)
                           ,("hStatsMn",fhStatsMn)
                           ,("gStats",fgStats)
                           ,("v100",fv100)
                           ,("v90",fv90)
                           ,("v80",fv80)
                           ,("v70",fv70)
                           ,("v60",fv60)
                           ,("v50",fv50)
                           ,("v40",fv40)
                           ,("v30",fv30)
                           ,("v20",fv20)
                           ,("v10",fv10)
                           ,("v0", fv0)
                           ,("imgTut", fimgTut)]
                 , minSelect = 0
                 , arma = Nothing
                 , teclas = []
                 , tela = Menu Play
                 , menuImagens = (fMenuPlay, fMenuTutorial, fMenuExit)}
  
  playRelative janela fundo fr it desenha reageEventos reageTempo
