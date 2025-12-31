module Main where

import Labs2025
import Tarefa4
import Magic

-- | Definir aqui os testes do grupo para a Tarefa 4
testesTarefa4 :: [Estado]
testesTarefa4 = todosEstados

dataTarefa4 :: IO TaskData
dataTarefa4 = do
    let ins = testesTarefa4
    outs <- mapM (runTest . tatica) ins
    return $ T4 ins outs

main :: IO ()
main = runFeedback =<< dataTarefa4

-- | Mapas 
mapaTerra5x10 = [[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra]
                ,[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra]
                ,[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra]
                ,[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra]
                ,[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra]]

mapaAr5x10 = [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
             ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
             ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
             ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
             ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]]

mapaAr = [Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]

mapaTerra = [Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra]

mapaPedra = [Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra,Pedra]

-- | Estados
testeMina = 
    Estado
    { mapaEstado = 
        mapaTerra5x10
    , objetosEstado = 
        []
    , minhocasEstado =
        [ Minhoca {posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100, jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0, minaMinhoca = 1, dinamiteMinhoca = 0}
        , Minhoca {posicaoMinhoca = Just (2,3), vidaMinhoca = Viva 100, jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0, minaMinhoca = 0, dinamiteMinhoca = 0}
        ]
    }

testeMinaFalha = 
    Estado
    { mapaEstado = 
        mapaTerra5x10
    , objetosEstado = 
        []
    , minhocasEstado =
        [ Minhoca {posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100, jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0, minaMinhoca = 1, dinamiteMinhoca = 0}]
    }

testeBazucaNorte = 
    Estado
    { mapaEstado = 
        mapaAr5x10
    , objetosEstado = 
        []
    , minhocasEstado =
        [ Minhoca {posicaoMinhoca = Just (3,2), vidaMinhoca = Viva 100, jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 1, minaMinhoca = 0, dinamiteMinhoca = 0}
        , Minhoca {posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100, jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0, minaMinhoca = 0, dinamiteMinhoca = 0}
        ]
    }

testeBazucaBarril = 
    Estado
    { mapaEstado = 
        mapaAr5x10
    , objetosEstado = 
        [ Barril {posicaoBarril = (2,2), explodeBarril = False}]
    , minhocasEstado =
        [ Minhoca {posicaoMinhoca = Just (3,2), vidaMinhoca = Viva 100, jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 1, minaMinhoca = 0, dinamiteMinhoca = 0}]
    }

testeBazucaSaiMapa = 
    Estado
    { mapaEstado = 
        mapaAr5x10
    , objetosEstado = 
        []
    , minhocasEstado =
        [ Minhoca {posicaoMinhoca = Just (0,0), vidaMinhoca = Viva 100, jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 1, minaMinhoca = 0, dinamiteMinhoca = 0}]
    }

testeEscavadoraSul = 
    Estado
    { mapaEstado = 
        [mapaAr, mapaTerra, mapaTerra]
    , objetosEstado = 
        []
    , minhocasEstado =
        [ Minhoca {posicaoMinhoca = Just (0,5), vidaMinhoca = Viva 100, jetpackMinhoca = 0, escavadoraMinhoca = 2, bazucaMinhoca = 0, minaMinhoca = 0, dinamiteMinhoca = 0}]
    }

testeEscavadoraPedra = 
    Estado
    { mapaEstado = 
        [mapaAr, mapaPedra]
    , objetosEstado = 
        []
    , minhocasEstado =
        [ Minhoca {posicaoMinhoca = Just (0,5), vidaMinhoca = Viva 100, jetpackMinhoca = 0, escavadoraMinhoca = 2, bazucaMinhoca = 0, minaMinhoca = 0, dinamiteMinhoca = 0}]
    }

testeEscavadoraEste = 
    Estado
    { mapaEstado = 
        [mapaAr, mapaTerra]
    , objetosEstado = 
        []
    , minhocasEstado =
        [ Minhoca {posicaoMinhoca = Just (1,1), vidaMinhoca = Viva 100, jetpackMinhoca = 0, escavadoraMinhoca = 2, bazucaMinhoca = 0, minaMinhoca = 0, dinamiteMinhoca = 0}]
    }

testeMoveSemPos = 
    Estado
    { mapaEstado = 
        mapaAr5x10
    , objetosEstado = 
        []
    , minhocasEstado =
        [ Minhoca {posicaoMinhoca = Nothing, vidaMinhoca = Viva 100, jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0, minaMinhoca = 0, dinamiteMinhoca = 0}]
    }

testeMinViva = 
    Estado
    { mapaEstado = 
        mapaAr5x10
    , objetosEstado = 
        []
    , minhocasEstado =
        [ Minhoca {posicaoMinhoca = Just (0,0), vidaMinhoca = Morta, jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0, minaMinhoca = 0, dinamiteMinhoca = 0}
        , Minhoca {posicaoMinhoca = Just (1,1), vidaMinhoca = Viva 100, jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0, minaMinhoca = 0, dinamiteMinhoca = 0}
        ]
    }

todosEstados :: [Estado]
todosEstados =
  [ testeMina
  , testeMinaFalha
  , testeBazucaNorte
  , testeBazucaBarril
  , testeBazucaSaiMapa
  , testeEscavadoraSul
  , testeEscavadoraPedra
  , testeEscavadoraEste
  , testeMoveSemPos
  , testeMinViva
  ]
