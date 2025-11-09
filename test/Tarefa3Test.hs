module Main where

import Labs2025
import Tarefa3
import Magic
import Tarefa3

-- | Definir aqui os testes do grupo para a Tarefa 3
testesTarefa3 :: [Estado]
testesTarefa3 = todosEstados

dataTarefa3 :: IO TaskData
dataTarefa3 = do
    let ins = testesTarefa3
    outs <- mapM (runTest . avancaEstado) ins
    return $ T3 ins outs

main :: IO ()
main = runFeedback =<< dataTarefa3

-- Mapas
mapaAr = [[Ar,Ar,Ar]
        ,[Ar,Ar,Ar]
        ,[Ar,Ar,Ar]
        ] 

mapaAgua = [[Ar,Ar,Ar]
          ,[Ar,Ar,Ar]
          ,[Agua,Agua,Agua]
           ]

mapaBase = [[Ar,Ar,Ar,Ar,Ar,Ar]
           ,[Ar,Ar,Ar,Ar,Ar,Ar]
           ,[Ar,Ar,Ar,Ar,Ar,Ar]
           ,[Terra,Terra,Terra,Terra,Terra,Terra]
           ,[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]
           ]

-- Estados
minhocasCaem = 
    Estado
    { mapaEstado =
        mapaAr
    , objetosEstado =
        []
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (1,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 0, minaMinhoca = 1, dinamiteMinhoca = 0}
        ,Minhoca {posicaoMinhoca = Just (0,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

minhocaNaAgua = 
    Estado
    { mapaEstado =
        mapaAgua
    , objetosEstado =
        []
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (1,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 0, minaMinhoca = 1, dinamiteMinhoca = 0}
        ,Minhoca {posicaoMinhoca = Just (0,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

minhocaChao = 
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        []
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 0, minaMinhoca = 1, dinamiteMinhoca = 0}
        ,Minhoca {posicaoMinhoca = Just (1,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

minhocasFora =
    Estado
    { mapaEstado =
        mapaAr
    , objetosEstado =
        []
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 0, minaMinhoca = 1, dinamiteMinhoca = 0}
        ,Minhoca {posicaoMinhoca = Just (1,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

minhocasObj = 
    Estado
    { mapaEstado =
    mapaBase
    , objetosEstado =
        [Barril {posicaoBarril = (2,0), explodeBarril = False}
        ,Disparo {posicaoDisparo = (2,2), direcaoDisparo = Norte, tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (1,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 0, minaMinhoca = 1, dinamiteMinhoca = 0}
        ,Minhoca {posicaoMinhoca = Just (1,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

explodeeBarril = 
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Barril {posicaoBarril = (2,2), explodeBarril = True}
        ]
    , minhocasEstado =
        []
    }

explodeBazuca = 
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Disparo {posicaoDisparo = (3,3), direcaoDisparo = Sul, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

explodeMina = 
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Disparo {posicaoDisparo = (2,3), direcaoDisparo = Norte, tipoDisparo = Mina, tempoDisparo = Just 0, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

explodeDinamite = 
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Disparo {posicaoDisparo = (2,3), direcaoDisparo = Norte, tipoDisparo = Dinamite, tempoDisparo = Just 0, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

barrilAr =
    Estado
    { mapaEstado =
        mapaAr
    , objetosEstado =
        [Barril {posicaoBarril = (1,2), explodeBarril = False}
        ]
    , minhocasEstado =
        []
    }

barrilFora =
    Estado
    { mapaEstado =
        mapaAr
    , objetosEstado =
        [Barril {posicaoBarril = (2,2), explodeBarril = False}
        ]
    , minhocasEstado =
        []
    }

barrilAgua = 
    Estado
    { mapaEstado =
        [[Ar,Ar,Ar]
        ,[Agua,Agua,Agua]
        ,[Agua,Agua,Agua]
        ]
    , objetosEstado =
        [Barril {posicaoBarril = (1,1), explodeBarril = False}
        ]
    , minhocasEstado =
        []
    }


bazucadirecoes = 
        Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Disparo {posicaoDisparo = (2,4), direcaoDisparo = Noroeste, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0}
        ,Disparo {posicaoDisparo = (2,1), direcaoDisparo = Este, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 1}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ,Minhoca {posicaoMinhoca = Just (0,1), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

bazucaFora = 
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Disparo {posicaoDisparo = (1,5), direcaoDisparo = Nordeste, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

dinamite1 = 
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Disparo {posicaoDisparo = (1,1), direcaoDisparo = Nordeste, tipoDisparo = Dinamite, tempoDisparo = Just 4, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

dinamite2 = 
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Disparo {posicaoDisparo = (0,2), direcaoDisparo = Este, tipoDisparo = Dinamite, tempoDisparo = Just 3, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

dinamite3 = 
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Disparo {posicaoDisparo = (1,3), direcaoDisparo = Sudeste, tipoDisparo = Dinamite, tempoDisparo = Just 2, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

dinamite4 = 
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Disparo {posicaoDisparo = (2,4), direcaoDisparo = Sul, tipoDisparo = Dinamite, tempoDisparo = Just 1, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }
dinamite5 = 
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Disparo {posicaoDisparo = (2,4), direcaoDisparo = Norte, tipoDisparo = Dinamite, tempoDisparo = Just 0, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

dinamite6 = 
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Disparo {posicaoDisparo = (1,4), direcaoDisparo = Oeste, tipoDisparo = Dinamite, tempoDisparo = Just 3, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

dinamite7 = 
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Disparo {posicaoDisparo = (1,4), direcaoDisparo = Sudoeste, tipoDisparo = Dinamite, tempoDisparo = Just 3, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

dinamite8 = 
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Disparo {posicaoDisparo = (1,0), direcaoDisparo = Sudoeste, tipoDisparo = Dinamite, tempoDisparo = Just 3, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

dinamite9 =
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Disparo {posicaoDisparo = (1,2), direcaoDisparo = Norte, tipoDisparo = Dinamite, tempoDisparo = Just 3, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

dinamite10 = 
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Disparo {posicaoDisparo = (2,1), direcaoDisparo = Sudeste, tipoDisparo = Dinamite, tempoDisparo = Just 4, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }
dinamite11 =
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Disparo {posicaoDisparo = (2,1), direcaoDisparo = Sul, tipoDisparo = Dinamite, tempoDisparo = Just 4, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

dinamite12 =
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Disparo {posicaoDisparo = (2,1), direcaoDisparo = Norte, tipoDisparo = Dinamite, tempoDisparo = Just 4, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

dinamite13 =
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Disparo {posicaoDisparo = (2,1), direcaoDisparo = Sul, tipoDisparo = Dinamite, tempoDisparo = Just 4, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

dinaSaiNorte = 
    Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Ar,Terra,Terra,Terra,Terra]
        ,[Pedra,Ar,Pedra,Pedra,Pedra,Pedra]
        ]
    , objetosEstado =
        [Disparo {posicaoDisparo = (4,1), direcaoDisparo = Norte, tipoDisparo = Dinamite, tempoDisparo = Just 4, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

dinaSaiSul = 
    Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Ar,Terra,Terra,Terra,Terra]
        ,[Pedra,Ar,Pedra,Pedra,Pedra,Pedra]
        ]
    , objetosEstado =
        [Disparo {posicaoDisparo = (4,1), direcaoDisparo = Sul, tipoDisparo = Dinamite, tempoDisparo = Just 4, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

dinaSaiOeste = 
    Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Ar,Terra,Terra,Terra,Terra]
        ,[Pedra,Ar,Pedra,Pedra,Pedra,Pedra]
        ]
    , objetosEstado =
        [Disparo {posicaoDisparo = (4,1), direcaoDisparo = Oeste, tipoDisparo = Dinamite, tempoDisparo = Just 4, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

dinaSaiEste = 
    Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Ar,Terra,Terra,Terra,Terra]
        ,[Pedra,Ar,Pedra,Pedra,Pedra,Pedra]
        ]
    , objetosEstado =
        [Disparo {posicaoDisparo = (4,1), direcaoDisparo = Este, tipoDisparo = Dinamite, tempoDisparo = Just 4, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

dinaSaiNordeste = 
    Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Ar,Terra,Terra,Terra,Terra]
        ,[Pedra,Ar,Pedra,Pedra,Pedra,Pedra]
        ]
    , objetosEstado =
        [Disparo {posicaoDisparo = (4,1), direcaoDisparo = Nordeste, tipoDisparo = Dinamite, tempoDisparo = Just 4, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

dinaSaiSudeste = 
    Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Ar,Terra,Terra,Terra,Terra]
        ,[Pedra,Ar,Pedra,Pedra,Pedra,Pedra]
        ]
    , objetosEstado =
        [Disparo {posicaoDisparo = (4,1), direcaoDisparo = Sudeste, tipoDisparo = Dinamite, tempoDisparo = Just 4, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

dinaSaiSudoeste = 
    Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Ar,Terra,Terra,Terra,Terra]
        ,[Pedra,Ar,Pedra,Pedra,Pedra,Pedra]
        ]
    , objetosEstado =
        [Disparo {posicaoDisparo = (4,1), direcaoDisparo = Sudoeste, tipoDisparo = Dinamite, tempoDisparo = Just 4, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

dinaSaiNoroeste = 
    Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Ar,Terra,Terra,Terra,Terra]
        ,[Pedra,Ar,Pedra,Pedra,Pedra,Pedra]
        ]
    , objetosEstado =
        [Disparo {posicaoDisparo = (4,1), direcaoDisparo = Nordeste, tipoDisparo = Dinamite, tempoDisparo = Just 4, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

dinaParedeD = 
    Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Pedra,Ar,Ar]
        ,[Ar,Ar,Ar,Pedra,Ar,Ar]
        ,[Ar,Ar,Ar,Pedra,Ar,Ar]
        ,[Terra,Terra,Terra,Terra,Terra,Terra]
        ,[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]
        ]
    , objetosEstado =
        [Disparo {posicaoDisparo = (1,2), direcaoDisparo = Este, tipoDisparo = Dinamite, tempoDisparo = Just 3, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

dinaParedeD1 = 
    Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Pedra,Ar,Ar]
        ,[Ar,Ar,Ar,Pedra,Ar,Ar]
        ,[Ar,Ar,Ar,Pedra,Ar,Ar]
        ,[Terra,Terra,Terra,Terra,Terra,Terra]
        ,[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]
        ]
    , objetosEstado =
        [Disparo {posicaoDisparo = (1,2), direcaoDisparo = Nordeste, tipoDisparo = Dinamite, tempoDisparo = Just 3, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

dinaParedeD2 = 
    Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Pedra,Ar,Ar]
        ,[Ar,Ar,Ar,Pedra,Ar,Ar]
        ,[Ar,Ar,Ar,Pedra,Ar,Ar]
        ,[Terra,Terra,Terra,Terra,Terra,Terra]
        ,[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]
        ]
    , objetosEstado =
        [Disparo {posicaoDisparo = (1,2), direcaoDisparo = Sudeste , tipoDisparo = Dinamite, tempoDisparo = Just 3, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

dinamiteParedeE =
    Estado
    { mapaEstado =
        [[Ar,Ar,Pedra,Ar,Ar,Ar]
        ,[Ar,Ar,Pedra,Ar,Ar,Ar]
        ,[Ar,Ar,Pedra,Ar,Ar,Ar]
        ,[Terra,Terra,Pedra,Terra,Terra,Terra]
        ,[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]
        ]
    , objetosEstado =
        [Disparo {posicaoDisparo = (2,3), direcaoDisparo = Oeste, tipoDisparo = Dinamite, tempoDisparo = Just 4, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

dinamiteParedeE2 =
    Estado
    { mapaEstado =
        [[Ar,Ar,Pedra,Ar,Ar,Ar]
        ,[Ar,Ar,Pedra,Ar,Ar,Ar]
        ,[Ar,Ar,Pedra,Ar,Ar,Ar]
        ,[Terra,Terra,Pedra,Terra,Terra,Terra]
        ,[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]
        ]
    , objetosEstado =
        [Disparo {posicaoDisparo = (2,3), direcaoDisparo = Noroeste, tipoDisparo = Dinamite, tempoDisparo = Just 4, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

dinamiteParedeE3 =
    Estado
    { mapaEstado =
        [[Ar,Ar,Pedra,Ar,Ar,Ar]
        ,[Ar,Ar,Pedra,Ar,Ar,Ar]
        ,[Ar,Ar,Pedra,Ar,Ar,Ar]
        ,[Terra,Terra,Pedra,Terra,Terra,Terra]
        ,[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]
        ]
    , objetosEstado =
        [Disparo {posicaoDisparo = (2,3), direcaoDisparo = Sudoeste, tipoDisparo = Dinamite, tempoDisparo = Just 4, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

minaAr = 
    Estado
    { mapaEstado =
        mapaAr
    , objetosEstado =
        [Disparo {posicaoDisparo = (1,1), direcaoDisparo = Norte, tipoDisparo = Mina, tempoDisparo = Just 2, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

minaChao = 
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Disparo {posicaoDisparo = (2,3), direcaoDisparo = Norte, tipoDisparo = Mina, tempoDisparo = Just 2, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

minaFora = 
    Estado
    { mapaEstado =
        mapaAr
    , objetosEstado =
        [Disparo {posicaoDisparo = (1,1), direcaoDisparo = Norte, tipoDisparo = Mina, tempoDisparo = Just 2, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,1), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

minaAtiva = 
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Disparo {posicaoDisparo = (2,5), direcaoDisparo = Norte, tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ,Minhoca {posicaoMinhoca = Just (2,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

minaAtiva2 = 
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Disparo {posicaoDisparo = (2,5), direcaoDisparo = Norte, tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 1}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ,Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

minaNAtiva = 
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Disparo {posicaoDisparo = (2,5), direcaoDisparo = Norte, tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,4), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ,Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

minaCaiENorte =
    Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Terra,Ar,Terra,Terra,Terra]
        ,[Pedra,Pedra,Ar,Pedra,Pedra,Pedra]
        ]
    , objetosEstado =
        [Disparo {posicaoDisparo = (3,2), direcaoDisparo = Este, tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

sofremDanoDina = 
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Disparo {posicaoDisparo = (1,2), direcaoDisparo = Norte, tipoDisparo = Dinamite, tempoDisparo = Just 0, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ,Minhoca {posicaoMinhoca = Just (1,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

sofremDanoBarril = 
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Barril {posicaoBarril = (1,2), explodeBarril = True}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ,Minhoca {posicaoMinhoca = Just (1,3), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

sofremMortaMorre = 
    Estado
    { mapaEstado =
        mapaBase
    , objetosEstado =
        [Barril {posicaoBarril = (1,2), explodeBarril = True}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,2), vidaMinhoca = Morta, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ,Minhoca {posicaoMinhoca = Just (1,3), vidaMinhoca = Viva 10, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

todosEstados :: [Estado]
todosEstados =
    [ minhocasCaem
    , minhocaNaAgua
    , minhocaChao
    , minhocasFora
    , minhocasObj
    , explodeeBarril
    , explodeBazuca
    , explodeMina
    , explodeDinamite
    , barrilAr
    , barrilFora
    , barrilAgua
    , bazucadirecoes
    , bazucaFora
    , dinamite1
    , dinamite2
    , dinamite3
    , dinamite4
    , dinamite5
    , dinamite6
    , dinamite7
    , dinamite8
    , dinamite9
    , dinamite10
    , dinamite11
    , dinamite12
    , dinamite13
    , dinaSaiNorte
    , dinaSaiSul
    , dinaSaiOeste
    , dinaSaiNordeste
    , dinaSaiSudeste
    , dinaSaiSudoeste
    , dinaSaiNoroeste
    , dinaParedeD
    , dinaParedeD1
    , dinaParedeD2
    , dinamiteParedeE
    , dinamiteParedeE2
    , dinamiteParedeE3
    , minaAr
    , minaChao
    , minaFora
    , minaAtiva
    , minaAtiva2
    , minaNAtiva
    , minaCaiENorte
    , sofremDanoDina
    , sofremDanoBarril
    , sofremMortaMorre
    ]



