module Main where

import Labs2025
import Tarefa2
import Magic
import Tarefa0_2025
import Tarefa0_geral

-- | Definir aqui os testes do grupo para a Tarefa 2
testesTarefa2 :: [(NumMinhoca,Jogada,Estado)]
testesTarefa2 = todasJogadas

dataTarefa2 :: IO TaskData
dataTarefa2 = do
    let ins = testesTarefa2
    outs <- mapM (\(i,j,e) -> runTest $ efetuaJogada i j e) ins
    return $ T2 ins outs

main :: IO ()
main = runFeedback =<< dataTarefa2

-- Estados
estadoBase = 
  Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Terra,Terra,Terra,Terra,Terra]
        ,[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]
        ]
    , objetosEstado =
        []
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ,Minhoca {posicaoMinhoca = Just (1,5), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ,Minhoca {posicaoMinhoca = Just (2,2), vidaMinhoca = Morta, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

estadoAgua =
  Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Agua,Agua,Agua,Agua,Terra]
        ,[Agua,Agua,Agua,Agua,Agua,Agua]
        ]
    , objetosEstado =
        []
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ,Minhoca {posicaoMinhoca = Just (2,5), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

estadoSemMunicao = 
  Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Terra,Terra,Terra,Terra,Terra]
        ,[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]
        ]
    , objetosEstado =
        []
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0, minaMinhoca = 0, dinamiteMinhoca = 0}
        ,Minhoca {posicaoMinhoca = Just (2,5), vidaMinhoca = Viva 100, jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0, minaMinhoca = 0, dinamiteMinhoca = 0}
        ]
    }

estadoComDisparos = 
  Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Terra,Terra,Terra,Terra,Terra]
        ,[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]
        ]
    , objetosEstado =
        [Disparo {posicaoDisparo = (0,0), direcaoDisparo = Norte, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0}
        ,Disparo {posicaoDisparo = (0,1), direcaoDisparo = Norte, tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 0}
        ,Disparo {posicaoDisparo = (0,2), direcaoDisparo = Norte, tipoDisparo = Dinamite, tempoDisparo = Just 2, donoDisparo = 0}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0, minaMinhoca = 0, dinamiteMinhoca = 0}
        ,Minhoca {posicaoMinhoca = Just (2,5), vidaMinhoca = Viva 100, jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0, minaMinhoca = 0, dinamiteMinhoca = 0}
        ]
    }

estadoPedra =
  Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]
        ,[Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]
        ]
    , objetosEstado =
        []
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (2,0), vidaMinhoca = Viva 100, jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0, minaMinhoca = 0, dinamiteMinhoca = 0}
        ,Minhoca {posicaoMinhoca = Just (2,5), vidaMinhoca = Viva 100, jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0, minaMinhoca = 0, dinamiteMinhoca = 0}
        ]
    }

-- Testes

mvMinhocaMorta = (2,(Move Norte),estadoBase)

mvValido = (0,(Move Norte),estadoBase)

mvTerra = (0,(Move Sudoeste),estadoBase)

mvNSalta = (1,(Move Nordeste),estadoBase)

mvSalta = (0,(Move Nordeste),estadoBase)

mvNoAr = (1,(Move Sul),estadoBase)

mvFora = (0,(Move Oeste),estadoBase)

mvAgua = (1,(Move Sudoeste),estadoAgua)

dpMorta = (2,(Dispara Bazuca Norte),estadoBase)

dpSemMunicao1 = (1,(Dispara Dinamite Oeste),estadoSemMunicao)

dpSemMunicao2 = (1,(Dispara Bazuca Oeste),estadoSemMunicao)

dpSemMunicao3 = (1,(Dispara Mina Oeste),estadoSemMunicao)

dpSemMunicao4 = (1,(Dispara Jetpack Oeste),estadoSemMunicao)

dpSemMunicao5 = (1,(Dispara Escavadora Oeste),estadoSemMunicao)

dpJaExiste1 = (0,(Dispara Bazuca Norte),estadoComDisparos)

dpJaExiste2 = (0,(Dispara Mina Norte),estadoComDisparos)

dpJaExiste3 = (0,(Dispara Dinamite Norte),estadoComDisparos)

dpJPvalido = (1,(Dispara Jetpack Norte),estadoBase)

dpJPinvalido = (1,(Dispara Jetpack Sudoeste),estadoBase)

dpJPfora = (1,(Dispara Jetpack Este),estadoBase)

dpEVvalido = (0,(Dispara Escavadora Sul),estadoBase)

dpEVpedra = (0,(Dispara Escavadora Sul),estadoPedra)

dpEVfora = (0,(Dispara Escavadora Oeste),estadoPedra)

dpBZvalido = (1,(Dispara Bazuca Noroeste),estadoBase)

dpBZfora = (1,(Dispara Bazuca Este),estadoBase)

dpBZbaixo = (1,(Dispara Bazuca Sul),estadoBase)

dpMNvalido = (0,(Dispara Mina Norte),estadoBase)

dpMNvalido2 = (0,(Dispara Mina Sul),estadoBase)

dpMNfora = (0,(Dispara Mina Sudoeste),estadoBase)

dpMNterra = (0,(Dispara Mina Sudeste),estadoBase)

dpDMvalido = (1,(Dispara Dinamite Noroeste),estadoBase)

dpDMvalido2 = (1,(Dispara Dinamite Sul),estadoBase)

dpDMfora = (1,(Dispara Dinamite Sudeste),estadoBase)

dpDMterra = (1,(Dispara Dinamite Sudoeste),estadoBase)

todasJogadas :: [(NumMinhoca, Jogada, Estado)]
todasJogadas =
    [ mvMinhocaMorta
    , mvValido
    , mvTerra
    , mvNSalta
    , mvSalta
    , mvNoAr
    , mvFora
    , mvAgua
    , dpMorta
    , dpSemMunicao1
    , dpSemMunicao2
    , dpSemMunicao3
    , dpSemMunicao4
    , dpSemMunicao5
    , dpJaExiste1
    , dpJaExiste2
    , dpJaExiste3
    , dpJPvalido
    , dpJPinvalido
    , dpJPfora
    , dpEVvalido
    , dpEVpedra
    , dpEVfora
    , dpBZvalido
    , dpBZfora
    , dpBZbaixo
    , dpMNvalido
    , dpMNvalido2
    , dpMNfora
    , dpMNterra
    , dpDMvalido
    , dpDMvalido2
    , dpDMfora
    , dpDMterra
    ]













