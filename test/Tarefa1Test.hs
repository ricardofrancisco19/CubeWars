module Main where

import Labs2025
import Tarefa1
import Magic

-- | Definir aqui os testes do grupo para a Tarefa 1
testesTarefa1 :: [Estado]
testesTarefa1 = estadostodos

dataTarefa1 :: IO TaskData
dataTarefa1 = do
    let ins = testesTarefa1
    outs <- mapM (runTest . validaEstado) ins
    return $ T1 ins outs

main :: IO ()
main = runFeedback =<< dataTarefa1

-- mapas validos
mapavazio = []

--minhocas validas
mok = Minhoca {posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}

--objetos validos
bok = Barril {posicaoBarril = (0,0), explodeBarril = False}

ev1 = Estado {mapaEstado = mapavazio, minhocasEstado = [mok], objetosEstado = [bok]}

estadostodos = [ev1]