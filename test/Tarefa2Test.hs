module Main where

import Labs2025
import Tarefa2
import Magic
import Tarefa0_2025
import Tarefa0_geral

-- | Definir aqui os testes do grupo para a Tarefa 2
testesTarefa2 :: [(NumMinhoca,Jogada,Estado)]
testesTarefa2 = 
     [(0, Move Este,       s01)  
     ,(0, Move Oeste,      s02)  
     ,(0, Move Norte,      s03) 
     ,(0, Move Norte,      s04)  
     ,(0, Move Nordeste,   s05)  
     ,(0, Move Noroeste,   s06) 
     ,(0, Move Sudeste,    s07)  
     ,(0, Move Sudoeste,   s08)  
     ,(0, Move Sul,        s09)  
     ,(0, Move Este,       s10) 
     ,(0, Move Este,       s11)  
     ,(0, Move Oeste,      s12) 
     ,(0, Move Norte,      s13)  
     ,(0, Move Este,       s14)  
     ,(0, Dispara Bazuca Norte, s15)
     ,(0, Dispara Bazuca Norte, s16) 
     ,(0, Dispara Bazuca Norte, s17)
     ,(1, Dispara Bazuca Norte, s18)
     ,(0, Dispara Mina Este,  s19)
     ,(0, Dispara Mina Este,  s20) 
     ,(0, Dispara Mina Este,  s21) 
     ,(0, Dispara Mina Este,  s22) 
     ,(0, Dispara Dinamite Sul, s23) 
     ,(0, Dispara Dinamite Sul, s24)
     ,(0, Dispara Dinamite Sul, s25) 
     ,(0, Dispara Dinamite Sul, s26) 
     ,(0, Dispara Jetpack Este, s27) 
     ,(0, Dispara Jetpack Este, s28) 
     ,(0, Dispara Jetpack Oeste, s29) 
     ,(0, Dispara Escavadora Norte, s30)
     ,(0, Dispara Escavadora Norte, s31) 
     ,(0, Dispara Escavadora Norte, s32) 
     ,(0, Dispara Escavadora Norte, s33) 
     ,(1, Move Oeste, s34) 
     ,(0, Dispara Bazuca Norte, s35) 
     ,(0, Dispara Mina Sul, s36)
     ,(0, Dispara Dinamite Oeste, s37)
     ,(0, Dispara Bazuca Norte, s38) 
     ,(0, Move Nordeste, s39)
     ,(0, Move Noroeste, s40)
     ,(0, Move Sudeste, s41)
     ,(0, Move Sudoeste, s42)
     ,(0, Dispara Bazuca Norte, s43) 
     ,(0, Move Norte, s44) 
     ,(0, Move Sul, s45)   
     ,(0, Dispara Mina Este, s46)
     ,(0, Move Este, s47)     
     ,(0, Dispara Dinamite Sul, s48)
     ,(1, Dispara Bazuca Norte, s49)
     ,(1, Dispara Mina Sul, s50)
     ,(0, Move Norte, s51) 
     ,(0, Move Norte, s52) 
     ,(0, Dispara Escavadora Norte, s53) 
     ,(0, Dispara Bazuca Noroeste, s54) 
     ,(0, Dispara Mina Noroeste, s55)   
     ,(0, Dispara Dinamite Noroeste, s56)
     ,(0, Dispara Jetpack Noroeste, s57)  
     ,(0, Move Oeste, s58) 
     ,(0, Move Este, s59)  
     ,(0, Dispara Bazuca Norte, s60) 
     ,(1, Dispara Dinamite Norte, s61) 
     ,(0, Dispara Mina Norte, s62)
     ]

dataTarefa2 :: IO TaskData
dataTarefa2 = do
    let ins = testesTarefa2
    outs <- mapM (\(i,j,e) -> runTest $ efetuaJogada i j e) ins
    return $ T2 ins outs

main :: IO ()
main = runFeedback =<< dataTarefa2

-- =====================================================================
-- 1. Movimento: várias condições
-- =====================================================================

s01 :: Estado
s01 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 90
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                              , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

s02 :: Estado
s02 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (2,3), vidaMinhoca = Viva 80
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                              , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

s03 :: Estado
s03 = Estado
  { mapaEstado = [ [Ar,Ar,Ar]
                 , [Terra,Ar,Ar]
                 , [Ar,Ar,Ar] ]
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (1,0), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0
                              , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

s04 :: Estado
s04 = Estado
  { mapaEstado = [ [Ar,Ar]
                 , [Ar,Ar] ]
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0
                              , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

s05 :: Estado
s05 = Estado
  { mapaEstado = replicate 4 (replicate 4 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 70
                              , jetpackMinhoca = 1, escavadoraMinhoca = 0, bazucaMinhoca = 0
                              , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

s06 :: Estado
s06 = Estado
  { mapaEstado = replicate 4 (replicate 4 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 60
                              , jetpackMinhoca = 2, escavadoraMinhoca = 0, bazucaMinhoca = 1
                              , minaMinhoca = 1, dinamiteMinhoca = 0 }]
  }

s07 :: Estado
s07 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (1,1), vidaMinhoca = Viva 50
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                              , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

s08 :: Estado
s08 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (1,3), vidaMinhoca = Viva 40
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                              , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

s09 :: Estado
s09 = Estado
  { mapaEstado = [ [Ar,Ar,Ar]
                 , [Ar,Agua,Ar]
                 , [Ar,Ar,Ar] ]
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (0,1), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                              , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

s10 :: Estado
s10 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = [Barril { posicaoBarril = (2,3), explodeBarril = False }]
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 70
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                              , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

s11 :: Estado
s11 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = []
  , minhocasEstado =
      [ Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 70
                , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                , minaMinhoca = 1, dinamiteMinhoca = 1 }
      , Minhoca { posicaoMinhoca = Just (2,3), vidaMinhoca = Viva 80
                , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                , minaMinhoca = 1, dinamiteMinhoca = 1 } ]
  }

s12 :: Estado
s12 = Estado
  { mapaEstado = replicate 2 (replicate 2 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 50
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                              , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

s13 :: Estado
s13 = Estado
  { mapaEstado = replicate 3 (replicate 3 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (1,1), vidaMinhoca = Morta
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                              , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

s14 :: Estado
s14 = Estado
  { mapaEstado = replicate 3 (replicate 3 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Nothing, vidaMinhoca = Morta
                              , jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0
                              , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

-- Bazuca group
s15 :: Estado
s15 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (3,3), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 2
                              , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

s16 :: Estado
s16 = Estado
  { mapaEstado = replicate 4 (replicate 4 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0
                              , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

s17 :: Estado
s17 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = [Disparo { posicaoDisparo = (1,1), direcaoDisparo = Norte, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0 }]
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 1
                              , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

s18 :: Estado
s18 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = [Disparo { posicaoDisparo = (1,1), direcaoDisparo = Norte, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 1 }]
  , minhocasEstado =
      [ Minhoca { posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100
                , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 0
                , minaMinhoca = 0, dinamiteMinhoca = 0 }
      , Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100
                , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                , minaMinhoca = 1, dinamiteMinhoca = 1 } ]
  }

-- Mina group
s19 :: Estado
s19 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                              , minaMinhoca = 2, dinamiteMinhoca = 1 }]
  }

s20 :: Estado
s20 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = [Barril { posicaoBarril = (2,3), explodeBarril = False }]
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                              , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

s21 :: Estado
s21 = Estado
  { mapaEstado = replicate 4 (replicate 4 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (1,1), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0
                              , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

s22 :: Estado
s22 = Estado
  { mapaEstado = replicate 2 (replicate 2 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (0,1), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                              , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

-- Dinamite group
s23 :: Estado
s23 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (3,2), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                              , minaMinhoca = 1, dinamiteMinhoca = 2 }]
  }

s24 :: Estado
s24 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = [Barril { posicaoBarril = (3,3), explodeBarril = False }]
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (3,2), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                              , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

s25 :: Estado
s25 = Estado
  { mapaEstado = replicate 2 (replicate 2 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (0,1), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                              , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

s26 :: Estado
s26 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                              , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

-- Jetpack group
s27 :: Estado
s27 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 90
                              , jetpackMinhoca = 1, escavadoraMinhoca = 0, bazucaMinhoca = 0
                              , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

s28 :: Estado
s28 = Estado
  { mapaEstado = replicate 3 (replicate 3 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (1,1), vidaMinhoca = Viva 90
                              , jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0
                              , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

s29 :: Estado
s29 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = []
  , minhocasEstado =
      [ Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100
                , jetpackMinhoca = 1, escavadoraMinhoca = 0, bazucaMinhoca = 0
                , minaMinhoca = 0, dinamiteMinhoca = 0 }
      , Minhoca { posicaoMinhoca = Just (2,3), vidaMinhoca = Viva 80
                , jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0
                , minaMinhoca = 0, dinamiteMinhoca = 0 } ]
  }

-- Escavadora group
s30 :: Estado
s30 = Estado
  { mapaEstado = [ [Ar,Ar,Ar]
                 , [Ar,Terra,Ar]
                 , [Ar,Ar,Ar] ]
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (2,1), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 0, escavadoraMinhoca = 1, bazucaMinhoca = 0
                              , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

s31 :: Estado
s31 = Estado
  { mapaEstado = [ [Ar,Ar,Ar]
                 , [Ar,Pedra,Ar]
                 , [Ar,Ar,Ar] ]
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (2,1), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 0, escavadoraMinhoca = 1, bazucaMinhoca = 0
                              , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

s32 :: Estado
s32 = Estado
  { mapaEstado = [ [Ar,Ar]
                 , [Ar,Terra] ]
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (1,0), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0
                              , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

s33 :: Estado
s33 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 0, escavadoraMinhoca = 1, bazucaMinhoca = 0
                              , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

-- composite and interactions
s34 :: Estado
s34 = Estado
  { mapaEstado = replicate 6 (replicate 6 Ar)
  , objetosEstado = []
  , minhocasEstado =
      [ Minhoca { posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100
                , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                , minaMinhoca = 1, dinamiteMinhoca = 1 }
      , Minhoca { posicaoMinhoca = Just (3,3), vidaMinhoca = Viva 80
                , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                , minaMinhoca = 1, dinamiteMinhoca = 1 } ]
  }

s35 :: Estado
s35 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = [Barril { posicaoBarril = (1,1), explodeBarril = False }]
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 2
                              , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

s36 :: Estado
s36 = Estado
  { mapaEstado = replicate 2 (replicate 2 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (0,1), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                              , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

s37 :: Estado
s37 = Estado
  { mapaEstado = replicate 2 (replicate 2 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 2
                              , minaMinhoca = 1, dinamiteMinhoca = 2 }]
  }

s38 :: Estado
s38 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = [Barril { posicaoBarril = (1,1), explodeBarril = False }]
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 90
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                              , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

-- directions edge cases
s39 :: Estado
s39 = s05  -- reuse small map (valid NE)
s40 :: Estado
s40 = s06  -- reuse small map (valid NW)
s41 :: Estado
s41 = s07  -- reuse (SE)
s42 :: Estado
s42 = s08  -- reuse (SW)

-- munition & life edge
s43 :: Estado
s43 = Estado
  { mapaEstado = replicate 4 (replicate 4 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (2,1), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 1
                              , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

s44 :: Estado
s44 = Estado
  { mapaEstado = replicate 3 (replicate 3 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (1,2), vidaMinhoca = Viva 0
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                              , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

s45 :: Estado
s45 = Estado
  { mapaEstado = replicate 3 (replicate 3 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (1,1), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 2, escavadoraMinhoca = 2, bazucaMinhoca = 2
                              , minaMinhoca = 2, dinamiteMinhoca = 2 }]
  }

s46 :: Estado
s46 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado =
      [ Disparo { posicaoDisparo = (1,1), direcaoDisparo = Norte, tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 0 }
      , Disparo { posicaoDisparo = (1,2), direcaoDisparo = Norte, tipoDisparo = Dinamite, tempoDisparo = Just 3, donoDisparo = 1 } ]
  , minhocasEstado =
      [ Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100
                , jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0
                , minaMinhoca = 1, dinamiteMinhoca = 1 }
      , Minhoca { posicaoMinhoca = Just (4,4), vidaMinhoca = Viva 80
                , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                , minaMinhoca = 1, dinamiteMinhoca = 1 } ]
  }

s47 :: Estado
s47 = Estado
  { mapaEstado = replicate 6 (replicate 6 Ar)
  , objetosEstado =
      [ Barril { posicaoBarril = (1,1), explodeBarril = False }
      , Barril { posicaoBarril = (1,2), explodeBarril = False }
      , Disparo { posicaoDisparo = (2,2), direcaoDisparo = Norte, tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 0 } ]
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (4,4), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                              , minaMinhoca = 1, dinamiteMinhoca = 1 } ]
  }

s48 :: Estado
s48 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = [Barril { posicaoBarril = (3,3), explodeBarril = False }]
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (3,2), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                              , minaMinhoca = 1, dinamiteMinhoca = 2 }]
  }

s49 :: Estado
s49 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = [Disparo { posicaoDisparo = (1,1), direcaoDisparo = Norte, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0 }]
  , minhocasEstado =
      [ Minhoca { posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100
                , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                , minaMinhoca = 0, dinamiteMinhoca = 0 }
      , Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100
                , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 0
                , minaMinhoca = 0, dinamiteMinhoca = 0 } ]
  }

s50 :: Estado
s50 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = []
  , minhocasEstado =
      [ Minhoca { posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100
                , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 0
                , minaMinhoca = 1, dinamiteMinhoca = 0 }
      , Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100
                , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                , minaMinhoca = 0, dinamiteMinhoca = 1 } ]
  }

s51 :: Estado
s51 = Estado
  { mapaEstado = [ [Ar,Ar,Ar]
                 , [Terra,Ar,Ar]
                 , [Ar,Ar,Ar] ]
  , objetosEstado = [Barril { posicaoBarril = (0,1), explodeBarril = False }]
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (1,0), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0
                              , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

s52 :: Estado
s52 = s04 -- reuse the air example (moving north invalid)

s53 :: Estado
s53 = Estado
  { mapaEstado = [ [Ar,Ar,Ar]
                 , [Ar,Terra,Ar]
                 , [Ar,Ar,Ar] ]
  , objetosEstado = [Barril { posicaoBarril = (1,0), explodeBarril = False }]
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (2,1), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 0, escavadoraMinhoca = 1, bazucaMinhoca = 0
                              , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

s54 :: Estado
s54 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 1, escavadoraMinhoca = 0, bazucaMinhoca = 1
                              , minaMinhoca = 1, dinamiteMinhoca = 0 }]
  }

s55 :: Estado
s55 = s19

s56 :: Estado
s56 = s23

s57 :: Estado
s57 = s27

s58 :: Estado
s58 = Estado
  { mapaEstado = [ [Ar,Ar,Ar]
                 , [Ar,Pedra,Ar]
                 , [Ar,Ar,Ar] ]
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (1,0), vidaMinhoca = Viva 40
                              , jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0
                              , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

s59 :: Estado
s59 = Estado
  { mapaEstado = [ [Ar,Ar,Ar]
                 , [Ar,Terra,Ar]
                 , [Ar,Ar,Ar] ]
  , objetosEstado = []
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (1,2), vidaMinhoca = Viva 80
                              , jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0
                              , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

s60 :: Estado
s60 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = [ Disparo { posicaoDisparo = (1,1), direcaoDisparo = Norte, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0 }
                    , Barril { posicaoBarril = (2,3), explodeBarril = False } ]
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 2
                              , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

s61 :: Estado
s61 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = []
  , minhocasEstado =
      [ Minhoca { posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100
                , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 0
                , minaMinhoca = 0, dinamiteMinhoca = 0 }
      , Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100
                , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                , minaMinhoca = 1, dinamiteMinhoca = 1 } ]
  }

s62 :: Estado
s62 = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado =
      [ Disparo { posicaoDisparo = (3,3), direcaoDisparo = Norte, tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 1 } ]
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                              , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }


  