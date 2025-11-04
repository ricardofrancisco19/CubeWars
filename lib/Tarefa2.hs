{-|
Module      : Tarefa2
Description : Efetuar jogadas.

Módulo para a realização da Tarefa 2 de LI1\/LP1 em 2025\/26.
-}
module Tarefa2 where

import Labs2025
import Tarefa1
import Tarefa0_2025 

-- | Função principal da Tarefa 2. Recebe o índice de uma minhoca na lista de minhocas, uma jogada, um estado e retorna um novo estado em que essa minhoca efetuou essa jogada.
efetuaJogada :: NumMinhoca -> Jogada -> Estado -> Estado
efetuaJogada n (Move d) e 
 | movValido n (Move d) e && validaEstado e = if ePosicaoMatrizValida pS (mapaEstado e) then if t == Agua then e {minhocasEstado = alteraMorre n (minhocasEstado e) (Move d)}  else e {minhocasEstado = alteraPosicao n (minhocasEstado e) (Move d)} 
                                              else e {minhocasEstado = listMiMorre n (minhocasEstado e) (Move d)}
 | otherwise = e
     where Just m = nMinhoca n (minhocasEstado e) 
           Just p = posicaoMinhoca m 
           pS = movePosicao d p 
           Just t = encontraPosicaoMatriz pS (mapaEstado e)
efetuaJogada n (Dispara ta d) e
 | ta == Jetpack = if dispValido n (Dispara Jetpack d) e && validaEstado e then e {minhocasEstado = usaJetEscav n (minhocasEstado e) e (Dispara Jetpack d)} else e
 | ta == Escavadora = if dispValido n (Dispara Escavadora d) e && validaEstado e then if encontraPosicaoMatriz pd (mapaEstado e) == Nothing then e {minhocasEstado = usaJetEscav n (minhocasEstado e) e (Dispara Escavadora d)} else e {minhocasEstado = usaJetEscav n (minhocasEstado e) e (Dispara Escavadora d) , mapaEstado = destroiPosicao pd (mapaEstado e)} else e
 | ta == Bazuca = if dispValido n (Dispara Bazuca d) e && validaEstado e then e {objetosEstado = usaBazuca n e (Dispara Bazuca d), minhocasEstado = reduzMunicao n (minhocasEstado e) (Dispara Bazuca d)} else e
 | ta == Mina = if dispValido n (Dispara Mina d) e && validaEstado e then e {objetosEstado = usadisparo n e (Dispara Mina d), minhocasEstado = reduzMunicao n (minhocasEstado e) (Dispara Mina d)} else e
 | ta == Dinamite = if dispValido n (Dispara Dinamite d) e && validaEstado e then e {objetosEstado = usadisparo n e (Dispara Dinamite d), minhocasEstado = reduzMunicao n (minhocasEstado e) (Dispara Dinamite d)} else e
 | otherwise = e 
    where Just m = nMinhoca n (minhocasEstado e) 
          Just p = posicaoMinhoca m
          pd = movePosicao d p
          Just t = encontraPosicaoMatriz pd (mapaEstado e)

e111 = Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Ar,Ar,Ar,Pedra]
        ,[Terra,Terra,Terra,Pedra,Pedra]
        ]
    , objetosEstado =
        [
        ]
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (3,3), vidaMinhoca = Viva 100, jetpackMinhoca = 60, escavadoraMinhoca = 2, bazucaMinhoca = 2, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

e0 = Estado
    { mapaEstado =
        [[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Terra,Terra,Terra,Terra,Ar,Ar,Ar,Ar,Ar]
        ,[Terra,Terra,Terra,Terra,Terra,Pedra,Pedra,Agua,Agua,Agua]
        ]
    , objetosEstado =
        []
    , minhocasEstado =
        [Minhoca {posicaoMinhoca = Just (0,5), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ,Minhoca {posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 0, jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0, minaMinhoca = 0, dinamiteMinhoca = 0}
        ]
    }

m0 = [Minhoca {posicaoMinhoca = Just (0,5), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ,Minhoca {posicaoMinhoca = Just (2,2), vidaMinhoca = Viva 0, jetpackMinhoca = 0, escavadoraMinhoca = 0, bazucaMinhoca = 0, minaMinhoca = 0, dinamiteMinhoca = 0}
        ]

usaJetEscav :: NumMinhoca -> [Minhoca] -> Estado -> Jogada -> [Minhoca]
usaJetEscav 0 (m:ms) e (Dispara ta d)
 | ta == Jetpack = if ePosicaoEstadoLivre pd e then (m {posicaoMinhoca = Just (movePosicao d p) , jetpackMinhoca = (jetpackMinhoca m) - 1}) : ms else if ePosicaoMatrizValida pd (mapaEstado e) == False then (m {posicaoMinhoca = Nothing, vidaMinhoca = Morta, jetpackMinhoca = (jetpackMinhoca m) - 1}) : ms else (m {jetpackMinhoca = (jetpackMinhoca m) - 1}) : ms
 | ta == Escavadora = if encontraPosicaoMatriz pd (mapaEstado e) == Nothing then (m {escavadoraMinhoca = (escavadoraMinhoca m) - 1}) : ms else if t == Pedra then (m {escavadoraMinhoca = (escavadoraMinhoca m) - 1}) : ms else (m {posicaoMinhoca = Just (movePosicao d p) , escavadoraMinhoca = (escavadoraMinhoca m) - 1}) : ms
    where Just p = posicaoMinhoca m
          pd = movePosicao d p
          Just t = encontraPosicaoMatriz pd (mapaEstado e)
usaJetEscav n (m:ms) e (Dispara ta d) = m : usaJetEscav (n-1) ms e (Dispara ta d)

usadisparo :: NumMinhoca -> Estado -> Jogada -> [Objeto]
usadisparo n e (Dispara ta d)
 | ta == Mina = if ePosicaoEstadoLivre pd e then disM : (objetosEstado e) else if ePosicaoMatrizValida pd (mapaEstado e) then (disM {posicaoDisparo = p}) : (objetosEstado e) else objetosEstado e
 | ta == Dinamite = if ePosicaoEstadoLivre pd e then disD : (objetosEstado e) else if ePosicaoMatrizValida pd (mapaEstado e) then (disD {posicaoDisparo = p}) : (objetosEstado e) else objetosEstado e
    where Just m = nMinhoca n (minhocasEstado e) 
          Just p = posicaoMinhoca m 
          pd = movePosicao d p
          disM = Disparo {posicaoDisparo = pd, direcaoDisparo = d, tipoDisparo = ta, tempoDisparo = Nothing, donoDisparo = n}
          disD = Disparo {posicaoDisparo = pd, direcaoDisparo = d, tipoDisparo = ta, tempoDisparo = Just 4, donoDisparo = n}

usaBazuca :: NumMinhoca -> Estado -> Jogada -> [Objeto]
usaBazuca n e (Dispara Bazuca d) = if ePosicaoMatrizValida pd (mapaEstado e) then (Disparo {posicaoDisparo = pd, direcaoDisparo = d, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = n}) : (objetosEstado e) else objetosEstado e
    where Just m = nMinhoca n (minhocasEstado e) 
          Just p = posicaoMinhoca m
          pd = movePosicao d p

reduzMunicao :: NumMinhoca -> [Minhoca] -> Jogada -> [Minhoca]
reduzMunicao 0 (m:ms) (Dispara ta d)
 | ta == Mina = (m {minaMinhoca = (minaMinhoca m) - 1}) : ms 
 | ta == Dinamite = (m {dinamiteMinhoca = (dinamiteMinhoca m) - 1}) : ms
 | ta == Bazuca = (m {bazucaMinhoca = (bazucaMinhoca m) - 1}) : ms
reduzMunicao n e (Dispara ta d) = reduzMunicao (n-1) e (Dispara ta d) 

alteraPosicao :: NumMinhoca -> [Minhoca] -> Jogada -> [Minhoca]
alteraPosicao 0 (m:ms) (Move d) = (m {posicaoMinhoca = Just (movePosicao d pm)}) : ms 
    where Just pm = posicaoMinhoca m 
alteraPosicao n (m:ms) (Move d) = m : alteraPosicao (n-1) ms (Move d)

listMiMorre :: NumMinhoca -> [Minhoca] -> Jogada -> [Minhoca]
listMiMorre 0 (m:ms) (Move d) = (m {vidaMinhoca = Morta, posicaoMinhoca = Nothing}) : ms
listMiMorre n (m:ms) (Move d) = m : listMiMorre (n-1) ms (Move d)

alteraMorre :: NumMinhoca -> [Minhoca] -> Jogada -> [Minhoca]
alteraMorre 0 (m:ms) (Move d) = (m {vidaMinhoca = Morta, posicaoMinhoca = Just (movePosicao d pm)}) : ms
    where Just pm = posicaoMinhoca m 
alteraMorre n (m:ms) (Move d) = m : alteraMorre (n-1) ms (Move d)

movValido :: NumMinhoca -> Jogada -> Estado -> Bool
movValido n (Move d) e = let Just m = nMinhoca n (minhocasEstado e)
                         in indiceValido n (minhocasEstado e) && 
                            minhocaViva n e &&
                            posicaoMovLivre n (Move d) e && 
                            minhocaSalta n (Move d) e &&
                            noAr n (Move d) e

indiceValido :: NumMinhoca -> [Minhoca] -> Bool
indiceValido n mis = if n <= minhocaMax mis && n>=0 then True else False

posicaoMovLivre :: NumMinhoca -> Jogada -> Estado -> Bool
posicaoMovLivre n (Move d) e = if np == movePosicaoJanela (x,y) d mi then ePosicaoEstadoLivre np e else True 
    where Just m = nMinhoca n (minhocasEstado e)
          Just mi = posicaoMinhoca m
          np = movePosicao d mi
          x = length (mapaEstado e) 
          y = length (head (mapaEstado e))

nMinhoca :: NumMinhoca -> [Minhoca] -> Maybe Minhoca
nMinhoca 0 (m:ms) = Just m
nMinhoca n (m:ms) = if n > length (m:ms) - 1 then Nothing else nMinhoca (n-1) ms 

minhocaViva :: NumMinhoca -> Estado -> Bool
minhocaViva n e = if (vidaMinhoca m) == Morta then False else True
    where Just m = nMinhoca n (minhocasEstado e)

posicaoAbaixo :: Posicao -> Posicao
posicaoAbaixo (x,y) = (x+1,y)

minhocaSalta :: NumMinhoca -> Jogada -> Estado -> Bool
minhocaSalta n (Move d) e = if d == Norte || d == Nordeste || d == Noroeste then eTerrenoOpaco pa else True
    where Just m = nMinhoca n (minhocasEstado e)
          Just pm = posicaoMinhoca m
          Just pa = encontraPosicaoMatriz (posicaoAbaixo pm) (mapaEstado e)

noAr :: NumMinhoca -> Jogada -> Estado -> Bool
noAr n (Move _ ) e = let Just m = nMinhoca n (minhocasEstado e)
                         Just pm = posicaoMinhoca m
                         Just pa = encontraPosicaoMatriz (posicaoAbaixo pm) (mapaEstado e)
                     in pa /= Ar && pa /= Agua

dispValido :: NumMinhoca -> Jogada -> Estado -> Bool
dispValido n (Dispara ta d) e = let Just m = nMinhoca n (minhocasEstado e)
                                in indiceValido n (minhocasEstado e) && 
                                minhocaViva n e &&
                                jaTemDisparo n (Dispara ta d) e &&
                                municaoSufic n (Dispara ta d) e

municaoSufic :: NumMinhoca -> Jogada -> Estado -> Bool
municaoSufic n (Dispara ta d) e
 | ta == Jetpack = jetpackMinhoca m > 0
 | ta == Bazuca = bazucaMinhoca m > 0 
 | ta == Dinamite = dinamiteMinhoca m > 0
 | ta == Mina = minaMinhoca m > 0
 | ta == Escavadora = escavadoraMinhoca m > 0
    where Just m = nMinhoca n (minhocasEstado e)

jaTemDisparo :: NumMinhoca -> Jogada -> Estado -> Bool
jaTemDisparo n (Dispara ta _) e = if numDisparos ta n (objetosEstado e) == 1 then False else True

e43 = Estado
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
        [Minhoca {posicaoMinhoca = Just (6,19), vidaMinhoca = Viva 100, jetpackMinhoca = 60, escavadoraMinhoca = 0, bazucaMinhoca = 0, minaMinhoca = 1, dinamiteMinhoca = 1}
        ,Minhoca {posicaoMinhoca = Just (8,14), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ,Minhoca {posicaoMinhoca = Nothing, vidaMinhoca = Morta, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
        ]
    }

mil = Minhoca {posicaoMinhoca = Just (7,14), vidaMinhoca = Viva 100, jetpackMinhoca = 1, escavadoraMinhoca = 1, bazucaMinhoca = 1, minaMinhoca = 1, dinamiteMinhoca = 1}
