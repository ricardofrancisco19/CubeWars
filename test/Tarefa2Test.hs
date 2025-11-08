module Main where

import Labs2025
import Tarefa2
import Magic
import Tarefa0_2025
import Tarefa0_geral

-- | Definir aqui os testes do grupo para a Tarefa 2
testesTarefa2 :: [(NumMinhoca,Jogada,Estado)]
testesTarefa2 = todosEstadosT2

dataTarefa2 :: IO TaskData
dataTarefa2 = do
    let ins = testesTarefa2
    outs <- mapM (\(i,j,e) -> runTest $ efetuaJogada i j e) ins
    return $ T2 ins outs

main :: IO ()
main = runFeedback =<< dataTarefa2

-- ============================================================
--  Mapas base
-- ============================================================

mapaBasico :: Mapa
mapaBasico =
  [ [Ar, Ar, Ar, Ar, Ar]
  , [Ar, Ar, Ar, Ar, Ar]
  , [Terra, Terra, Terra, Terra, Terra]
  ]

mapaComAgua :: Mapa
mapaComAgua =
  [ [Ar, Ar, Ar, Ar, Ar]
  , [Agua, Agua, Agua, Agua, Agua]
  , [Terra, Terra, Terra, Terra, Terra]
  ]

-- ============================================================
--  1. Movimentar
-- ============================================================

-- 1.1 Minhoca viva pode mover-se para posição livre
estado2_1a_moverValido :: Estado
estado2_1a_moverValido = Estado
  { mapaEstado = mapaBasico
  , objetosEstado = []
  , minhocasEstado =
      [ Minhoca
          { posicaoMinhoca = Just (1,1)
          , vidaMinhoca = Viva 100
          , jetpackMinhoca = 1
          , escavadoraMinhoca = 1
          , bazucaMinhoca = 1
          , minaMinhoca = 1
          , dinamiteMinhoca = 1
          }
      ]
  }

-- 1.2 Minhoca morta não se pode mover
estado2_1b_moverMorta :: Estado
estado2_1b_moverMorta = Estado
  { mapaEstado = mapaBasico
  , objetosEstado = []
  , minhocasEstado =
      [ Minhoca
          { posicaoMinhoca = Just (1,1)
          , vidaMinhoca = Morta
          , jetpackMinhoca = 1
          , escavadoraMinhoca = 1
          , bazucaMinhoca = 1
          , minaMinhoca = 1
          , dinamiteMinhoca = 1
          }
      ]
  }

-- 1.3 Posição de destino ocupada → movimento inválido
estado2_1c_moverParaOcupado :: Estado
estado2_1c_moverParaOcupado = Estado
  { mapaEstado = mapaBasico
  , objetosEstado = []
  , minhocasEstado =
      [ Minhoca {posicaoMinhoca = Just (1,1), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
      , Minhoca {posicaoMinhoca = Just (1,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
      ]
  }

-- 1.4 Minhoca tenta mover-se para fora do mapa → morre
estado2_1d_moverForaMapa :: Estado
estado2_1d_moverForaMapa = Estado
  { mapaEstado = mapaBasico
  , objetosEstado = []
  , minhocasEstado =
      [ Minhoca {posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
      ]
  }

-- 1.5 Minhoca move-se para cima (salta) estando no chão
estado2_1e_saltoValido :: Estado
estado2_1e_saltoValido = Estado
  { mapaEstado = mapaBasico
  , objetosEstado = []
  , minhocasEstado =
      [ Minhoca {posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
      ]
  }

-- 1.6 Minhoca tenta saltar no ar → inválido
estado2_1f_saltoNoAr :: Estado
estado2_1f_saltoNoAr = Estado
  { mapaEstado = mapaBasico
  , objetosEstado = []
  , minhocasEstado =
      [ Minhoca {posicaoMinhoca = Just (0,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
      ]
  }

-- 1.7 Minhoca move-se para água → morre
estado2_1g_moverParaAgua :: Estado
estado2_1g_moverParaAgua = Estado
  { mapaEstado = mapaComAgua
  , objetosEstado = []
  , minhocasEstado =
      [ Minhoca {posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
      ]
  }

-- ============================================================
--  2. Disparar
-- ============================================================

-- 2.1 Minhoca viva dispara bazuca (válido)
estado2_2a_disparoBazucaValido :: Estado
estado2_2a_disparoBazucaValido = Estado
  { mapaEstado = mapaBasico
  , objetosEstado = []
  , minhocasEstado =
      [ Minhoca {posicaoMinhoca = Just (1,1), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 2, minaMinhoca = 1, dinamiteMinhoca = 1}
      ]
  }

-- 2.2 Minhoca tenta disparar sem munições
estado2_2b_semMunicoes :: Estado
estado2_2b_semMunicoes = Estado
  { mapaEstado = mapaBasico
  , objetosEstado = []
  , minhocasEstado =
      [ Minhoca {posicaoMinhoca = Just (1,1), vidaMinhoca = Viva 100, jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0, minaMinhoca = 0, dinamiteMinhoca = 0}
      ]
  }

-- 2.3 Disparo existente do mesmo tipo → não pode disparar novamente
estado2_2c_disparoExistente :: Estado
estado2_2c_disparoExistente = Estado
  { mapaEstado = mapaBasico
  , objetosEstado =
      [ Disparo {posicaoDisparo = (1,1), direcaoDisparo = Este, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0} ]
  , minhocasEstado =
      [ Minhoca {posicaoMinhoca = Just (1,1), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
      ]
  }

-- 2.4 Disparo de mina com tempo inválido (>2)
estado2_2d_disparoMinaTempoInvalido :: Estado
estado2_2d_disparoMinaTempoInvalido = Estado
  { mapaEstado = mapaBasico
  , objetosEstado =
      [ Disparo {posicaoDisparo = (1,1), direcaoDisparo = Este, tipoDisparo = Mina, tempoDisparo = Just 5, donoDisparo = 0} ]
  , minhocasEstado =
      [ Minhoca {posicaoMinhoca = Just (1,1), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
      ]
  }

-- 2.5 Disparo de dinamite com tempo válido (entre 0 e 4)
estado2_2e_disparoDinamiteValido :: Estado
estado2_2e_disparoDinamiteValido = Estado
  { mapaEstado = mapaBasico
  , objetosEstado =
      [ Disparo {posicaoDisparo = (1,1), direcaoDisparo = Este, tipoDisparo = Dinamite, tempoDisparo = Just 3, donoDisparo = 0} ]
  , minhocasEstado =
      [ Minhoca {posicaoMinhoca = Just (1,1), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
      ]
  }

-- ============================================================
--  Lista final (sem strings)
-- ============================================================

todosEstadosT2 :: [Estado]
todosEstadosT2 =
  [ estado2_1a_moverValido
  , estado2_1b_moverMorta
  , estado2_1c_moverParaOcupado
  , estado2_1d_moverForaMapa
  , estado2_1e_saltoValido
  , estado2_1f_saltoNoAr
  , estado2_1g_moverParaAgua
  , estado2_2a_disparoBazucaValido
  , estado2_2b_semMunicoes
  , estado2_2c_disparoExistente
  , estado2_2d_disparoMinaTempoInvalido
  , estado2_2e_disparoDinamiteValido
  ]