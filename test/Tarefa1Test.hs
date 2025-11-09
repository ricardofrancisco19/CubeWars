module Main where

import Labs2025
import Tarefa1
import Magic

-- | Definir aqui os testes do grupo para a Tarefa 1
testesTarefa1 :: [Estado]
testesTarefa1 = todosEstados

dataTarefa1 :: IO TaskData
dataTarefa1 = do
    let ins = testesTarefa1
    outs <- mapM (runTest . validaEstado) ins
    return $ T1 ins outs

main :: IO ()
main = runFeedback =<< dataTarefa1

-- 1.a Mapa não vazio e válido 
estado1a_mapaValido :: Estado
estado1a_mapaValido = Estado
  { mapaEstado = [ [Ar, Ar, Ar, Ar]
                 , [Terra, Terra, Pedra, Agua]
                 , [Ar, Ar, Ar, Terra] ]
  , objetosEstado = []
  , minhocasEstado = []
  }

-- 1.a Mapa vazio
estado1a_mapaVazio :: Estado
estado1a_mapaVazio = Estado
  { mapaEstado = []
  , objetosEstado = []
  , minhocasEstado = []
  }

-- 1.b Mapa não retângular 
estado1b_mapaNaoRetangular :: Estado
estado1b_mapaNaoRetangular = Estado
  { mapaEstado = [ [Ar, Ar, Ar]
                 , [Ar, Terra, Pedra, Agua]
                 ]
  , objetosEstado = []
  , minhocasEstado = []
  }

-- 1.c Mapa com todos os terrenos 
estado1c_terrenosValidos :: Estado
estado1c_terrenosValidos = Estado
  { mapaEstado = [ [Ar, Agua, Terra, Pedra]
                 , [Ar, Ar, Terra, Ar] ]
  , objetosEstado = []
  , minhocasEstado = []
  }

-- 2.a.i Barril com uma posição válida e livre 
estado2a1_barrilValido :: Estado
estado2a1_barrilValido = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = [ Barril { posicaoBarril = (2,2), explodeBarril = False } ]
  , minhocasEstado = []
  }

-- 2.a.i Barril numa posição ocupada por outro barril 
estado2a1_barrilSobreOutroBarril :: Estado
estado2a1_barrilSobreOutroBarril = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = [ Barril { posicaoBarril = (1,1), explodeBarril = False }
                    , Barril { posicaoBarril = (1,1), explodeBarril = False } ]
  , minhocasEstado = []
  }

-- 2.a.i Barril numa posição onde tem uma minhoca
estado2a1_barrilSobreMinhoca :: Estado
estado2a1_barrilSobreMinhoca = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = [ Barril { posicaoBarril = (2,2), explodeBarril = False } ]
  , minhocasEstado =
      [ Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100
                , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                , minaMinhoca = 1, dinamiteMinhoca = 1 } ]
  }

-- 2.a.ii Mina numa posição ocupada por um barril
estado2a2_minaSobreBarril :: Estado
estado2a2_minaSobreBarril = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado =
      [ Barril { posicaoBarril = (3,3), explodeBarril = False }
      , Disparo { posicaoDisparo = (3,3), direcaoDisparo = Norte
                , tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 0 } ]
  , minhocasEstado = []
  }

-- 2.a.ii Mina numa posição válida 
estado2a2_minaValida :: Estado
estado2a2_minaValida = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado =
      [ Disparo { posicaoDisparo = (1,1), direcaoDisparo = Sul
                , tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 0 } ]
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                              , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

-- 2.c.i Disparo de Jetpack 
estado2c1_disparoJetpack :: Estado
estado2c1_disparoJetpack = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado =
      [ Disparo { posicaoDisparo = (2,2), direcaoDisparo = Este
                , tipoDisparo = Jetpack, tempoDisparo = Nothing, donoDisparo = 0 } ]
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100
               , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
               , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

-- 2.c.ii Bazuca sem tempo 
estado2c2_bazucaSemTempo :: Estado
estado2c2_bazucaSemTempo = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado =
      [ Disparo { posicaoDisparo = (1,0), direcaoDisparo = Este
                , tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0 } ]
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                              , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

-- 2.c.ii Bazuca com tempo 3 
estado2c2_bazucaComTempo :: Estado
estado2c2_bazucaComTempo = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado =
      [ Disparo { posicaoDisparo = (1,1), direcaoDisparo = Norte
                , tipoDisparo = Bazuca, tempoDisparo = Just 3, donoDisparo = 0 } ]
  , minhocasEstado = []
  }

-- 2.c.ii Mina com tempo 2 que é válido
estado2c2_minaTempoValido :: Estado
estado2c2_minaTempoValido = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado =
      [ Disparo { posicaoDisparo = (2,1), direcaoDisparo = Sul
                , tipoDisparo = Mina, tempoDisparo = Just 2, donoDisparo = 0 } ]
  , minhocasEstado = []
  }

-- 2.c.ii Mina com tempo 3 que é inválido
estado2c2_minaTempoInvalido :: Estado
estado2c2_minaTempoInvalido = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado =
      [ Disparo { posicaoDisparo = (2,1), direcaoDisparo = Sul
                , tipoDisparo = Mina, tempoDisparo = Just 3, donoDisparo = 0 } ]
  , minhocasEstado = []
  }

-- 2.c.ii Dinamite com tempo 4 que é válido
estado2c2_dinamiteTempoValido :: Estado
estado2c2_dinamiteTempoValido = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado =
      [ Disparo { posicaoDisparo = (0,1), direcaoDisparo = Oeste
                , tipoDisparo = Dinamite, tempoDisparo = Just 4, donoDisparo = 0 } ]
  , minhocasEstado = []
  }

-- 2.c.ii Dinamite com tempo 5 que é inválido
estado2c2_dinamiteTempoInvalido :: Estado
estado2c2_dinamiteTempoInvalido = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado =
      [ Disparo { posicaoDisparo = (0,1), direcaoDisparo = Oeste
                , tipoDisparo = Dinamite, tempoDisparo = Just 5, donoDisparo = 0 } ]
  , minhocasEstado = []
  }

-- 2.c.iii Disparo com uma minhoca inválida 
estado2c3_minhocaInvalida :: Estado
estado2c3_minhocaInvalida = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado =
      [ Disparo { posicaoDisparo = (1,1), direcaoDisparo = Norte
                , tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 5 } ] 
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100
               , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
               , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

-- 2.c.iii A mesma minhoca com dois disparos do mesmo tipo 
estado2c3_minhocaComMesmoDisparo :: Estado
estado2c3_minhocaComMesmoDisparo = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado =
      [ Disparo { posicaoDisparo = (1,0), direcaoDisparo = Este
                , tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0 }
      , Disparo { posicaoDisparo = (2,0), direcaoDisparo = Este
                , tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0 } ]
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100
               , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
               , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

-- 3.a Minhoca sem posição  
estado3a_minhocaSemPosicao :: Estado
estado3a_minhocaSemPosicao = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = []
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Nothing, vidaMinhoca = Morta
               , jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0
               , minaMinhoca = 0, dinamiteMinhoca = 0 } ]
  }

-- 3.a Minhoca com uma posição fora do mapa
estado3a_minhocaForaMapa :: Estado
estado3a_minhocaForaMapa = Estado
  { mapaEstado = replicate 3 (replicate 3 Ar)
  , objetosEstado = []
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Just (10,10), vidaMinhoca = Viva 50
               , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
               , minaMinhoca = 1, dinamiteMinhoca = 1 } ]
  }

-- 3.b Minhoca numa posição ocupada por um barril 
estado3b_minhocaSobreBarril :: Estado
estado3b_minhocaSobreBarril = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = [ Barril { posicaoBarril = (2,2), explodeBarril = False } ]
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100
               , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
               , minaMinhoca = 1, dinamiteMinhoca = 1 } ]
  }

-- 3.b Minhoca numa posição ocupada por outra minhoca
estado3b_minhocaSobreOutraMinhoca :: Estado
estado3b_minhocaSobreOutraMinhoca = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = []
  , minhocasEstado =
      [ Minhoca { posicaoMinhoca = Just (1,1), vidaMinhoca = Viva 100
                , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                , minaMinhoca = 1, dinamiteMinhoca = 1 }
      , Minhoca { posicaoMinhoca = Just (1,1), vidaMinhoca = Viva 80
                , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                , minaMinhoca = 1, dinamiteMinhoca = 1 } ]
  }

-- 3.c Minhoca sem posição (está morta)
estado3c_minhocaMorta :: Estado
estado3c_minhocaMorta = Estado
  { mapaEstado = replicate 4 (replicate 4 Ar)
  , objetosEstado = []
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Nothing, vidaMinhoca = Morta
               , jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0
               , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

-- 3.c Minhoca sem posição mas viva 
estado3c_minhocaSemPosicaoViva :: Estado
estado3c_minhocaSemPosicaoViva = Estado
  { mapaEstado = replicate 4 (replicate 4 Ar)
  , objetosEstado = []
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Nothing, vidaMinhoca = Viva 50
               , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
               , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

-- 3.c Minhoca na água 
estado3c_minhocaAgua :: Estado
estado3c_minhocaAgua = Estado
  { mapaEstado = [ [Ar, Ar, Ar]
                 , [Ar, Agua, Ar]
                 , [Ar, Ar, Ar] ]
  , objetosEstado = []
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Just (1,1), vidaMinhoca = Morta
               , jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0
               , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

-- 3.c Minhoca na água mas viva
estado3c_minhocaAguaViva :: Estado
estado3c_minhocaAguaViva = Estado
  { mapaEstado = [ [Ar, Ar, Ar]
                 , [Ar, Agua, Ar]
                 , [Ar, Ar, Ar] ]
  , objetosEstado = []
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Just (1,1), vidaMinhoca = Viva 50
               , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
               , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

-- 3.d Minhocas vivas
estado3d_minhocasVivas :: Estado
estado3d_minhocasVivas = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = []
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 0
               , jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0
               , minaMinhoca = 0, dinamiteMinhoca = 0 }
      ,Minhoca { posicaoMinhoca = Just (1,1), vidaMinhoca = Viva 100
               , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
               , minaMinhoca = 1, dinamiteMinhoca = 1 } ]
  }

-- 3.d Minhoca viva mas com vida para além dos 100
estado3d_minhocaVidaInvalida :: Estado
estado3d_minhocaVidaInvalida = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = []
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 150
               , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
               , minaMinhoca = 1, dinamiteMinhoca = 1 } ]
  }

-- 3.e Municoes >= 0 
estado3e_municoesValidas :: Estado
estado3e_municoesValidas = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = []
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 80
               , jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0
               , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

-- 3.e Municoes negativas 
estado3e_municoesInvalidas :: Estado
estado3e_municoesInvalidas = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = []
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 80
               , jetpackMinhoca = -1, escavadoraMinhoca = 0, bazucaMinhoca = 0
               , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

-- Estado com falhas
estadoFalhas :: Estado
estadoFalhas = Estado
  { mapaEstado =
      [ [Ar, Ar, Ar, Ar]
      , [Ar, Agua, Ar, Ar]
      , [Ar, Ar, Ar, Ar] ]
  , objetosEstado =
      [ Disparo { posicaoDisparo = (1,1), direcaoDisparo = Norte
                , tipoDisparo = Jetpack, tempoDisparo = Nothing, donoDisparo = 0 } 
      , Disparo { posicaoDisparo = (0,0), direcaoDisparo = Este
                , tipoDisparo = Bazuca, tempoDisparo = Just 2, donoDisparo = 0 } 
      ]
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Just (1,1), vidaMinhoca = Viva 50
               , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
               , minaMinhoca = 1, dinamiteMinhoca = 1 } ] 
  }

-- Estado válido 
estadoValido :: Estado
estadoValido = Estado
  { mapaEstado = [ [Ar, Ar, Ar, Ar, Ar]
                 , [Ar, Terra, Terra, Ar, Ar]
                 , [Ar, Ar, Ar, Ar, Agua] ]
  , objetosEstado =
      [ Disparo { posicaoDisparo = (0,1), direcaoDisparo = Este, tipoDisparo = Bazuca
                , tempoDisparo = Nothing, donoDisparo = 0 }
      , Barril { posicaoBarril = (4,0), explodeBarril = False } ]
  , minhocasEstado =
      [ Minhoca { posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100
                , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                , minaMinhoca = 1, dinamiteMinhoca = 1 }
      , Minhoca { posicaoMinhoca = Just (1,1), vidaMinhoca = Morta
                , jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0
                , minaMinhoca = 0, dinamiteMinhoca = 0 } ]
  }

-- | Bazuca num terreno opaco
estado_a2_bazucaTerrecoOpaco :: Estado
estado_a2_bazucaTerrecoOpaco = Estado
  { mapaEstado = [ [Pedra, Pedra]
  , [Pedra, Pedra] ]
  , objetosEstado = [ Disparo { posicaoDisparo = (0,0), direcaoDisparo = Sul
  , tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0 } ]
  , minhocasEstado = []
  }


-- | Bazuca na superfície
estado_a2_bazucaNaSuperficie :: Estado
estado_a2_bazucaNaSuperficie = Estado
  { mapaEstado = [ [Ar, Terra]
  , [Ar, Ar] ]
  , objetosEstado = [ Disparo { posicaoDisparo = (0,1), direcaoDisparo = Sul
  , tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0 } ]
  , minhocasEstado = []
  }


-- | Disparo de Bazuca
estado_iib2_disparoBazuca :: Estado
estado_iib2_disparoBazuca = Estado
  { mapaEstado = replicate 3 (replicate 3 Ar)
  , objetosEstado = [ Disparo { posicaoDisparo = (1,1), direcaoDisparo = Este
  , tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0 } ]
  , minhocasEstado = []
  }


-- | Dinamite sem tempo 
estado_iic2_dinamiteSemTempo :: Estado
estado_iic2_dinamiteSemTempo = Estado
  { mapaEstado = replicate 3 (replicate 3 Ar)
  , objetosEstado = [ Disparo { posicaoDisparo = (0,0), direcaoDisparo = Norte
  , tipoDisparo = Dinamite, tempoDisparo = Nothing, donoDisparo = 0 } ]
  , minhocasEstado = []
  }


-- | Três disparos do mesmo tipo e da mesma Minhoca
estado_iiic2_tresDisparosMesmoTipo :: Estado
estado_iiic2_tresDisparosMesmoTipo = Estado
  { mapaEstado = replicate 4 (replicate 4 Ar)
  , objetosEstado = [ Disparo { posicaoDisparo = (0,0), direcaoDisparo = Norte
  , tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0 }
  , Disparo { posicaoDisparo = (1,1), direcaoDisparo = Sul
  , tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0 }
  , Disparo { posicaoDisparo = (2,2), direcaoDisparo = Este
  , tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0 } ]
  , minhocasEstado = [ Minhoca { posicaoMinhoca = Just (3,3), vidaMinhoca = Viva 100
  , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
  , minaMinhoca = 1, dinamiteMinhoca = 1 } ]
  }

todosEstados :: [Estado]
todosEstados =
  [ estado1a_mapaValido
  , estado1a_mapaVazio
  , estado1b_mapaNaoRetangular
  , estado1c_terrenosValidos
  , estado2a1_barrilValido
  , estado2a1_barrilSobreOutroBarril
  , estado2a1_barrilSobreMinhoca
  , estado2a2_minaSobreBarril
  , estado2a2_minaValida
  , estado2c1_disparoJetpack
  , estado2c2_bazucaSemTempo
  , estado2c2_bazucaComTempo
  , estado2c2_minaTempoValido
  , estado2c2_minaTempoInvalido
  , estado2c2_dinamiteTempoValido
  , estado2c2_dinamiteTempoInvalido
  , estado2c3_minhocaInvalida
  , estado2c3_minhocaComMesmoDisparo
  , estado3a_minhocaSemPosicao
  , estado3a_minhocaForaMapa
  , estado3b_minhocaSobreBarril
  , estado3b_minhocaSobreOutraMinhoca
  , estado3c_minhocaMorta
  , estado3c_minhocaSemPosicaoViva
  , estado3c_minhocaAgua
  , estado3c_minhocaAguaViva
  , estado3d_minhocasVivas
  , estado3d_minhocaVidaInvalida
  , estado3e_municoesValidas
  , estado3e_municoesInvalidas
  , estadoFalhas
  , estadoValido
  , estado_a2_bazucaTerrecoOpaco
  , estado_a2_bazucaNaSuperficie
  , estado_iib2_disparoBazuca
  , estado_iic2_dinamiteSemTempo
  , estado_iiic2_tresDisparosMesmoTipo
  ]

