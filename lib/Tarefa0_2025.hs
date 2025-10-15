{-|
Module      : Tarefa0_2025
Description : Funções auxiliares.

Módulo que define funções auxiliares que serão úteis na resolução do trabalho prático de LI1\/LP1 em 2025\/26.
-}

-- | Este módulo 
module Tarefa0_2025 where

import Labs2025

-- | Retorna a quantidade de munições disponíveis de uma minhoca para uma dada arma.
encontraQuantidadeArmaMinhoca :: TipoArma -> Minhoca -> Int
encontraQuantidadeArmaMinhoca Jetpack m =  jetpackMinhoca m 
encontraQuantidadeArmaMinhoca Escavadora m = escavadoraMinhoca m 
encontraQuantidadeArmaMinhoca Bazuca m = bazucaMinhoca m 
encontraQuantidadeArmaMinhoca Mina m = minaMinhoca m 
encontraQuantidadeArmaMinhoca Dinamite m = dinamiteMinhoca m 

-- | Atualiza a quantidade de munições disponíveis de uma minhoca para uma dada arma.
atualizaQuantidadeArmaMinhoca :: TipoArma -> Minhoca -> Int -> Minhoca
atualizaQuantidadeArmaMinhoca ta m n 
  | ta == Jetpack = m {jetpackMinhoca = jetpackMinhoca m + n}
  | ta == Escavadora = m {escavadoraMinhoca = escavadoraMinhoca m + n}
  | ta == Bazuca = m {bazucaMinhoca = bazucaMinhoca m + n}
  | ta == Mina = m {minaMinhoca = minaMinhoca m + n}
  | ta == Dinamite = m {dinamiteMinhoca = dinamiteMinhoca m + n}

-- | Verifica se um tipo de terreno é destrutível, i.e., pode ser destruído por explosões.
--
-- __NB:__ Apenas @Terra@ é destrutível.
eTerrenoDestrutivel :: Terreno -> Bool
eTerrenoDestrutivel t = if t == Terra then True else False

-- | Verifica se um tipo de terreno é opaco, i.e., não permite que objetos ou minhocas se encontrem por cima dele.
--
-- __NB:__ Apenas @Terra@ ou @Pedra@ são opacos.
eTerrenoOpaco :: Terreno -> Bool
eTerrenoOpaco t = if t == Terra || t == Pedra then True else False

-- | Verifica se uma posição do mapa está livre, i.e., pode ser ocupada por um objeto ou minhoca.
--
-- __NB:__ Uma posição está livre se não contiver um terreno opaco.
ePosicaoMapaLivre :: Posicao -> Mapa -> Bool
ePosicaoMapaLivre p m = 
    let (Just t) = encontraPosicaoMatriz p m 
    in if eTerrenoOpaco t == True then False else True 

-- | Verifica se uma posição do estado está livre, i.e., pode ser ocupada por um objeto ou minhoca.
--
-- __NB:__ Uma posição está livre se o mapa estiver livre e se não estiver já uma minhoca ou um barril nessa posição.
ePosicaoEstadoLivre :: Posicao -> Estado -> Bool
ePosicaoEstadoLivre p e = if ePosicaoMapaLivre p m && 
  
posicoesBarris :: [Objeto] -> [Posicao]
posicoesBarris [] = []
posicoesBarris (l:ls) = (posicaoBarril l) : posicoesBarris ls

eBarril :: Objeto -> Bool
eBarril Barril {} = True
eBarril _ = False

-- | Verifica se numa lista de objetos já existe um disparo feito para uma dada arma por uma dada minhoca.
minhocaTemDisparo :: TipoArma -> NumMinhoca -> [Objeto] -> Bool
minhocaTemDisparo = undefined

-- | Destrói uma dada posição no mapa (tipicamente como consequência de uma explosão).
--
-- __NB__: Só terrenos @Terra@ pode ser destruídos.
destroiPosicao :: Posicao -> Mapa -> Mapa
destroiPosicao p m = 
    let (Just t) = encontraPosicaoMatriz p m 
    in if  eTerrenoOpaco t == True then atualizaPosicaoMatriz p Ar m 
                                   else m 

-- Adiciona um novo objeto a um estado.
--
-- __NB__: A posição onde é inserido não é relevante.
adicionaObjeto :: Objeto -> Estado -> Estado
adicionaObjeto o e = e {objetosEstado = o : (objetosEstado e)}

e1 = Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Agua,Agua,Agua,Pedra,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra]
        ,[Agua,Agua,Agua,Terra,Terra,Terra,Pedra,Pedra,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Terra,Terra,Terra]
        ,[Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra,Terra]
        ]
    , objetosEstado =
        [Barril {posicaoBarril = (7,6), explodeBarril = False}
        ,Barril {posicaoBarril = (8,11), explodeBarril = False}
        ,Disparo {posicaoDisparo = (6,8), direcaoDisparo = Oeste, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0}
        ,Disparo {posicaoDisparo = (6,3), direcaoDisparo = Norte, tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 0}
        ,Disparo {posicaoDisparo = (4,11), direcaoDisparo = Norte, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 1}
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (5,17), vidaMinhoca = Viva 100, jetpackMinhoca = 60, escavadoraMinhoca = 0, bazucaMinhoca = 0, minaMinhoca = 1, dinamiteMinhoca = 1}
        ,Minhoca {posicaoMinhoca = Just (8,14), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

lo = [Barril {posicaoBarril = (7,6), explodeBarril = False}
        ,Barril {posicaoBarril = (8,11), explodeBarril = False}
        ,Disparo {posicaoDisparo = (6,8), direcaoDisparo = Oeste, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 0}
        ,Disparo {posicaoDisparo = (6,3), direcaoDisparo = Norte, tipoDisparo = Mina, tempoDisparo = Nothing, donoDisparo = 0}
        ,Disparo {posicaoDisparo = (4,11), direcaoDisparo = Norte, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = 1}
        ]