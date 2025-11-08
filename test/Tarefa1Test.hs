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

-- =====================================================================
-- 1. Mapa: várias condições
-- =====================================================================

-- 1.a Mapa não vazio e válido (válido)
estado1a_mapaValido :: Estado
estado1a_mapaValido = Estado
  { mapaEstado = [ [Ar, Ar, Ar, Ar]
                 , [Terra, Terra, Pedra, Agua]
                 , [Ar, Ar, Ar, Terra] ]
  , objetosEstado = []
  , minhocasEstado = []
  }

-- 1.a Mapa vazio (inválido)
-- Note: tipo Estado ainda é construível, mas representa mapa inválido para validação
estado1a_mapaVazio :: Estado
estado1a_mapaVazio = Estado
  { mapaEstado = []
  , objetosEstado = []
  , minhocasEstado = []
  }

-- 1.b Mapa não rectângular (linhas com comprimentos diferentes) (inválido)
estado1b_mapaNaoRetangular :: Estado
estado1b_mapaNaoRetangular = Estado
  { mapaEstado = [ [Ar, Ar, Ar]
                 , [Ar, Terra, Pedra, Agua] -- linha com comprimento diferente
                 ]
  , objetosEstado = []
  , minhocasEstado = []
  }

-- 1.c Mapa com todos terrenos válidos (Ar,Agua,Terra,Pedra) (válido)
estado1c_terrenosValidos :: Estado
estado1c_terrenosValidos = Estado
  { mapaEstado = [ [Ar, Agua, Terra, Pedra]
                 , [Ar, Ar, Terra, Ar] ]
  , objetosEstado = []
  , minhocasEstado = []
  }

-- =====================================================================
-- 2. Objetos: validações específicas
-- =====================================================================

-- 2.a.i Objeto (barril) com posição válida e livre (válido)
estado2a1_barrilValido :: Estado
estado2a1_barrilValido = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = [ Barril { posicaoBarril = (2,2), explodeBarril = False } ]
  , minhocasEstado = []
  }

-- 2.a.i Barril com posição ocupada por outra barril (inválido)
estado2a1_barrilSobreOutroBarril :: Estado
estado2a1_barrilSobreOutroBarril = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = [ Barril { posicaoBarril = (1,1), explodeBarril = False }
                    , Barril { posicaoBarril = (1,1), explodeBarril = False } ]
  , minhocasEstado = []
  }

-- 2.a.i Barril em posição ocupada por minhoca (inválido)
estado2a1_barrilSobreMinhoca :: Estado
estado2a1_barrilSobreMinhoca = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = [ Barril { posicaoBarril = (2,2), explodeBarril = False } ]
  , minhocasEstado =
      [ Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100
                , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                , minaMinhoca = 1, dinamiteMinhoca = 1 } ]
  }

-- 2.a.ii Mina/dinamite em posição ocupada por barril (inválido)
-- Representamos minas/dinamites como Disparo com tipo Mina/Dinamite e tempo (segundo especificação)
estado2a2_minaEmBarril :: Estado
estado2a2_minaEmBarril = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado =
      [ Barril { posicaoBarril = (3,3), explodeBarril = False }
      , Disparo { posicaoDisparo = (3,3), direcaoDisparo = Norte
                , tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 0 } ]
  , minhocasEstado = []
  }

-- 2.a.ii Mina/dinamite em posição livre (válido)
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

-- 2.c.i Disparo de Jetpack (inválido: não devem existir disparos de Jetpack)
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

-- 2.c.ii Coerência do tempo do disparo: Bazuca sem tempo (tempoDisparo == Nothing) (válido)
estado2c2_bazucaValida :: Estado
estado2c2_bazucaValida = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado =
      [ Disparo { posicaoDisparo = (1,0), direcaoDisparo = Este
                , tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0 } ]
  , minhocasEstado = [Minhoca { posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100
                              , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
                              , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

-- 2.c.ii Bazuca com tempo (inválido)
estado2c2_bazucaComTempo :: Estado
estado2c2_bazucaComTempo = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado =
      [ Disparo { posicaoDisparo = (1,1), direcaoDisparo = Norte
                , tipoDisparo = Bazuca, tempoDisparo = Just 3, donoDisparo = 0 } ]
  , minhocasEstado = []
  }

-- 2.c.ii Mina com tempo 0..2 (válido)
estado2c2_minaTempoValido :: Estado
estado2c2_minaTempoValido = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado =
      [ Disparo { posicaoDisparo = (2,1), direcaoDisparo = Sul
                , tipoDisparo = Mina, tempoDisparo = Just 2, donoDisparo = 0 } ]
  , minhocasEstado = []
  }

-- 2.c.ii Mina com tempo 3 (inválido)
estado2c2_minaTempoInvalido :: Estado
estado2c2_minaTempoInvalido = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado =
      [ Disparo { posicaoDisparo = (2,1), direcaoDisparo = Sul
                , tipoDisparo = Mina, tempoDisparo = Just 3, donoDisparo = 0 } ]
  , minhocasEstado = []
  }

-- 2.c.ii Dinamite com tempo 0..4 (válido)
estado2c2_dinamiteTempoValido :: Estado
estado2c2_dinamiteTempoValido = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado =
      [ Disparo { posicaoDisparo = (0,1), direcaoDisparo = Oeste
                , tipoDisparo = Dinamite, tempoDisparo = Just 4, donoDisparo = 0 } ]
  , minhocasEstado = []
  }

-- 2.c.ii Dinamite com tempo 5 (inválido)
estado2c2_dinamiteTempoInvalido :: Estado
estado2c2_dinamiteTempoInvalido = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado =
      [ Disparo { posicaoDisparo = (0,1), direcaoDisparo = Oeste
                , tipoDisparo = Dinamite, tempoDisparo = Just 5, donoDisparo = 0 } ]
  , minhocasEstado = []
  }

-- 2.c.iii Disparo com dono inválido (índice fora da lista) (inválido)
estado2c3_donoInvalido :: Estado
estado2c3_donoInvalido = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado =
      [ Disparo { posicaoDisparo = (1,1), direcaoDisparo = Norte
                , tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 5 } ] -- não existe minhoca 5
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100
               , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
               , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

-- 2.c.iii Mesmo dono com dois disparos do mesmo tipo (inválido)
estado2c3_donoDoisBazucas :: Estado
estado2c3_donoDoisBazucas = Estado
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

-- =====================================================================
-- 3. Minhocas: todas as subcondições
-- =====================================================================

-- 3.a Minhoca sem posição (Nothing) é válida (válido)
estado3a_minSemPosicaoValida :: Estado
estado3a_minSemPosicaoValida = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = []
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Nothing, vidaMinhoca = Morta
               , jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0
               , minaMinhoca = 0, dinamiteMinhoca = 0 } ]
  }

-- 3.a Minhoca com posição fora do mapa (inválido)
estado3a_minForaMapa :: Estado
estado3a_minForaMapa = Estado
  { mapaEstado = replicate 3 (replicate 3 Ar)
  , objetosEstado = []
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Just (10,10), vidaMinhoca = Viva 50
               , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
               , minaMinhoca = 1, dinamiteMinhoca = 1 } ]
  }

-- 3.b Minhoca em posição ocupada por barril (inválido)
estado3b_minEmBarril :: Estado
estado3b_minEmBarril = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = [ Barril { posicaoBarril = (2,2), explodeBarril = False } ]
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100
               , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
               , minaMinhoca = 1, dinamiteMinhoca = 1 } ]
  }

-- 3.b Minhoca em posição ocupada por outra minhoca (inválido)
estado3b_minEmOutraMinhoca :: Estado
estado3b_minEmOutraMinhoca = Estado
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

-- 3.c Minhoca sem posição deve estar morta (válido)
estado3c_semPosicaoMortas :: Estado
estado3c_semPosicaoMortas = Estado
  { mapaEstado = replicate 4 (replicate 4 Ar)
  , objetosEstado = []
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Nothing, vidaMinhoca = Morta
               , jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0
               , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

-- 3.c Minhoca sem posição mas viva (inválido)
estado3c_semPosicaoViva :: Estado
estado3c_semPosicaoViva = Estado
  { mapaEstado = replicate 4 (replicate 4 Ar)
  , objetosEstado = []
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Nothing, vidaMinhoca = Viva 50
               , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
               , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

-- 3.c Minhoca em água tem de estar Morta (válido)
estado3c_emAguaMorta :: Estado
estado3c_emAguaMorta = Estado
  { mapaEstado = [ [Ar, Ar, Ar]
                 , [Ar, Agua, Ar]
                 , [Ar, Ar, Ar] ]
  , objetosEstado = []
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Just (1,1), vidaMinhoca = Morta
               , jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0
               , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

-- 3.c Minhoca em água mas viva (inválido)
estado3c_emAguaViva :: Estado
estado3c_emAguaViva = Estado
  { mapaEstado = [ [Ar, Ar, Ar]
                 , [Ar, Agua, Ar]
                 , [Ar, Ar, Ar] ]
  , objetosEstado = []
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Just (1,1), vidaMinhoca = Viva 50
               , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
               , minaMinhoca = 1, dinamiteMinhoca = 1 }]
  }

-- 3.d Quando viva, vida entre 0 e 100 (válido)
estado3d_vidaValida :: Estado
estado3d_vidaValida = Estado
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

-- 3.d Vida viva fora do intervalo (inválido)
estado3d_vidaInvalida :: Estado
estado3d_vidaInvalida = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = []
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 150
               , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
               , minaMinhoca = 1, dinamiteMinhoca = 1 } ]
  }

-- 3.e Municoes >= 0 (válido)
estado3e_municoesValidas :: Estado
estado3e_municoesValidas = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = []
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 80
               , jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0
               , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

-- 3.e Municoes negativas (inválido)
estado3e_municoesInvalidas :: Estado
estado3e_municoesInvalidas = Estado
  { mapaEstado = replicate 5 (replicate 5 Ar)
  , objetosEstado = []
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 80
               , jetpackMinhoca = -1, escavadoraMinhoca = 0, bazucaMinhoca = 0
               , minaMinhoca = 0, dinamiteMinhoca = 0 }]
  }

-- =====================================================================
-- Estados compostos que testam várias condições em conjunto
-- =====================================================================

-- Estado misto com múltiplas falhas (ex.: mapa válido, mas disparo inválido e minhoca em água viva)
estado_misto_variasFalhas :: Estado
estado_misto_variasFalhas = Estado
  { mapaEstado =
      [ [Ar, Ar, Ar, Ar]
      , [Ar, Agua, Ar, Ar]
      , [Ar, Ar, Ar, Ar] ]
  , objetosEstado =
      [ Disparo { posicaoDisparo = (1,1), direcaoDisparo = Norte
                , tipoDisparo = Jetpack, tempoDisparo = Nothing, donoDisparo = 0 } -- inválido
      , Disparo { posicaoDisparo = (0,0), direcaoDisparo = Este
                , tipoDisparo = Bazuca, tempoDisparo = Just 2, donoDisparo = 0 } -- inválido (bazuca com tempo)
      ]
  , minhocasEstado =
      [Minhoca { posicaoMinhoca = Just (1,1), vidaMinhoca = Viva 50
               , jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1
               , minaMinhoca = 1, dinamiteMinhoca = 1 } ] -- minhoca em agua viva -> inválido
  }

-- Estado válido complexo (ex.: mapa rectangular, objetos válidos, minhocas válidas)
estado_completo_valido :: Estado
estado_completo_valido = Estado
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

-- ================================================================
-- Estados adicionais para cobrir todos os ramos lógicos do código
-- ================================================================

-- | Bazuca dentro de terreno opaco (te e ta ambos opacos) -> deve devolver False
estado_a2_bazucaDentroPedra :: Estado
estado_a2_bazucaDentroPedra = Estado
  { mapaEstado = [ [Pedra, Pedra]
, [Pedra, Pedra] ]
, objetosEstado = [ Disparo { posicaoDisparo = (0,0), direcaoDisparo = Sul
, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0 } ]
, minhocasEstado = []
  }


-- | Bazuca na superfície (te opaco, ta não opaco) -> deve devolver True
estado_a2_bazucaNaSuperficie :: Estado
estado_a2_bazucaNaSuperficie = Estado
  { mapaEstado = [ [Ar, Terra]
, [Ar, Ar] ]
, objetosEstado = [ Disparo { posicaoDisparo = (0,1), direcaoDisparo = Sul
, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0 } ]
, minhocasEstado = []
  }


-- | Disparo não Mina/Dinamite (cobre último ramo do iib2)
estado_iib2_bazucaOutro :: Estado
estado_iib2_bazucaOutro = Estado
  { mapaEstado = replicate 3 (replicate 3 Ar)
, objetosEstado = [ Disparo { posicaoDisparo = (1,1), direcaoDisparo = Este
, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0 } ]
, minhocasEstado = []
  }


-- | Dinamite sem tempo (tempoDisparo = Nothing) -> inválido segundo iic2
estado_iic2_dinamiteSemTempo :: Estado
estado_iic2_dinamiteSemTempo = Estado
  { mapaEstado = replicate 3 (replicate 3 Ar)
, objetosEstado = [ Disparo { posicaoDisparo = (0,0), direcaoDisparo = Norte
, tipoDisparo = Dinamite, tempoDisparo = Nothing, donoDisparo = 0 } ]
, minhocasEstado = []
  }


-- | Dois disparos do mesmo tipo e mesmo dono (limite = 2) -> inválido
estado_iiic2_doisDisparosMesmoTipo :: Estado
estado_iiic2_doisDisparosMesmoTipo = Estado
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

-- =====================================================================
-- Lista de todos os estados (sem nomes)
-- =====================================================================

todosEstados :: [Estado]
todosEstados =
  [ estado1a_mapaValido
  , estado1a_mapaVazio
  , estado1b_mapaNaoRetangular
  , estado1c_terrenosValidos
  , estado2a1_barrilValido
  , estado2a1_barrilSobreOutroBarril
  , estado2a1_barrilSobreMinhoca
  , estado2a2_minaEmBarril
  , estado2a2_minaValida
  , estado2c1_disparoJetpack
  , estado2c2_bazucaValida
  , estado2c2_bazucaComTempo
  , estado2c2_minaTempoValido
  , estado2c2_minaTempoInvalido
  , estado2c2_dinamiteTempoValido
  , estado2c2_dinamiteTempoInvalido
  , estado2c3_donoInvalido
  , estado2c3_donoDoisBazucas
  , estado3a_minSemPosicaoValida
  , estado3a_minForaMapa
  , estado3b_minEmBarril
  , estado3b_minEmOutraMinhoca
  , estado3c_semPosicaoMortas
  , estado3c_semPosicaoViva
  , estado3c_emAguaMorta
  , estado3c_emAguaViva
  , estado3d_vidaValida
  , estado3d_vidaInvalida
  , estado3e_municoesValidas
  , estado3e_municoesInvalidas
  , estado_misto_variasFalhas
  , estado_completo_valido
  , estado_a2_bazucaDentroPedra
  , estado_a2_bazucaNaSuperficie
  , estado_iib2_bazucaOutro
  , estado_iic2_dinamiteSemTempo
  , estado_iiic2_doisDisparosMesmoTipo
  ]

