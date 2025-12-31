module Main where

import Labs2025
import Tarefa4
import Magic

-- | Definir aqui os testes do grupo para a Tarefa 4
testesTarefa4 :: [Estado]
testesTarefa4 = [Estado  
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Pedra,Agua,Agua,Agua,Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra]
        ]
    , objetosEstado =
        [Barril {posicaoBarril = (5,2), explodeBarril = False}]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (5,0), vidaMinhoca = Viva 100, jetpackMinhoca = 2, escavadoraMinhoca = 2, bazucaMinhoca = 2, minaMinhoca = 2, dinamiteMinhoca = 2}
        ,Minhoca {posicaoMinhoca = Just (5,12), vidaMinhoca = Viva 100, jetpackMinhoca = 2, escavadoraMinhoca = 2, bazucaMinhoca = 2, minaMinhoca = 2, dinamiteMinhoca = 2}
        ,Minhoca {posicaoMinhoca = Just (5,16), vidaMinhoca = Viva 100, jetpackMinhoca = 2, escavadoraMinhoca = 2, bazucaMinhoca = 2, minaMinhoca = 2, dinamiteMinhoca = 2}
        ,Minhoca {posicaoMinhoca = Just (5,4), vidaMinhoca = Viva 100, jetpackMinhoca = 2, escavadoraMinhoca = 2, bazucaMinhoca = 2, minaMinhoca = 2, dinamiteMinhoca = 2}
        ]
    }   ]


dataTarefa4 :: IO TaskData
dataTarefa4 = do
    let ins = testesTarefa4
    outs <- mapM (runTest . tatica) ins
    return $ T4 ins outs

main :: IO ()
main = runFeedback =<< dataTarefa4

