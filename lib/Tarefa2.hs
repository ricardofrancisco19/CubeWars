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

-- | Função que aplica o efeito do Jetpack ou da Escavadora para uma certa minhoca
--
-- __Regras Jetpack:__
-- A minhoca pode se mover em qualquer direção, apenas se a posição de destino estiver livre
--
-- __Regras Escavadora:__
-- Se o terreno for Terra, destrói a posição de destino e a minhoca vai para essa nova posição 
usaJetEscav :: NumMinhoca -> [Minhoca] -> Estado -> Jogada -> [Minhoca]
usaJetEscav 0 (m:ms) e (Dispara ta d)
 | ta == Jetpack = if ePosicaoEstadoLivre pd e then (m {posicaoMinhoca = Just (movePosicao d p) , jetpackMinhoca = (jetpackMinhoca m) - 1}) : ms else if ePosicaoMatrizValida pd (mapaEstado e) == False then (m {posicaoMinhoca = Nothing, vidaMinhoca = Morta, jetpackMinhoca = (jetpackMinhoca m) - 1}) : ms else (m {jetpackMinhoca = (jetpackMinhoca m) - 1}) : ms
 | ta == Escavadora = if encontraPosicaoMatriz pd (mapaEstado e) == Nothing then (m {posicaoMinhoca = Nothing, vidaMinhoca = Morta, escavadoraMinhoca = (escavadoraMinhoca m) - 1}) : ms else if t == Agua then (m {escavadoraMinhoca = (escavadoraMinhoca m) - 1, vidaMinhoca = Morta, posicaoMinhoca = Just pd}) : ms else if t == Pedra || elem pd (posicoesMinhocas (m:ms)) || elem pd (posicoesBarris (objetosEstado e)) then (m {escavadoraMinhoca = (escavadoraMinhoca m) - 1}) : ms else  (m {posicaoMinhoca = Just (movePosicao d p) , escavadoraMinhoca = (escavadoraMinhoca m) - 1}) : ms
    where Just p = posicaoMinhoca m
          pd = movePosicao d p
          pa = posicaoAbaixo p
          Just t = encontraPosicaoMatriz pd (mapaEstado e)
usaJetEscav n (m:ms) e (Dispara ta d) = m : usaJetEscav (n-1) ms e (Dispara ta d)

-- | Função que cria um disparo de Mina ou de Dinamite
--
-- __Regras Mina:__
-- O disparo é colocado na posição de destino se tiver livre e se não tiver, é colocado na posição atual da minhoca (sem tempo e na direção do disparo)
-- 
-- __Regras Dinamite:__
-- O disparo é colocado na posição de destino se tiver livre e se não tiver, é colocado na posição atual da minhoca (com tempo igual a 4 e na direção do disparo)
usadisparo :: NumMinhoca -> Estado -> Jogada -> [Objeto]
usadisparo n e (Dispara ta d)
 | ta == Mina = if ePosicaoEstadoLivre pd e then disM : (objetosEstado e) else if ePosicaoMatrizValida pd (mapaEstado e) then (disM {posicaoDisparo = p}) : (objetosEstado e) else objetosEstado e
 | ta == Dinamite = if ePosicaoEstadoLivre pd e then disD : (objetosEstado e) else if ePosicaoMatrizValida pd (mapaEstado e) then (disD {posicaoDisparo = p}) : (objetosEstado e) else objetosEstado e
    where Just m = nMinhoca n (minhocasEstado e) 
          Just p = posicaoMinhoca m 
          pd = movePosicao d p
          disM = Disparo {posicaoDisparo = pd, direcaoDisparo = d, tipoDisparo = ta, tempoDisparo = Nothing, donoDisparo = n}
          disD = Disparo {posicaoDisparo = pd, direcaoDisparo = d, tipoDisparo = ta, tempoDisparo = Just 4, donoDisparo = n}

-- | Função que cria um disparo de Bazuca se a posição de destino for válida
usaBazuca :: NumMinhoca -> Estado -> Jogada -> [Objeto]
usaBazuca n e (Dispara Bazuca d) = if ePosicaoMatrizValida pd (mapaEstado e) then (Disparo {posicaoDisparo = pd, direcaoDisparo = d, tipoDisparo = Bazuca, tempoDisparo = Nothing, donoDisparo = n}) : (objetosEstado e) else objetosEstado e
    where Just m = nMinhoca n (minhocasEstado e) 
          Just p = posicaoMinhoca m
          pd = movePosicao d p

-- | Função que reduz a munição de valor 1, a cada disparo efetuado 
reduzMunicao :: NumMinhoca -> [Minhoca] -> Jogada -> [Minhoca]
reduzMunicao 0 (m:ms) (Dispara ta d)
 | ta == Mina = (m {minaMinhoca = (minaMinhoca m) - 1}) : ms 
 | ta == Dinamite = (m {dinamiteMinhoca = (dinamiteMinhoca m) - 1}) : ms
 | ta == Bazuca = (m {bazucaMinhoca = (bazucaMinhoca m) - 1}) : ms
reduzMunicao n (m:ms) (Dispara ta d) = m : (reduzMunicao (n-1) ms (Dispara ta d)) 

-- | Função que altera a posição de uma certa minhoca para um dado movimento
alteraPosicao :: NumMinhoca -> [Minhoca] -> Jogada -> [Minhoca]
alteraPosicao 0 (m:ms) (Move d) = (m {posicaoMinhoca = Just (movePosicao d pm)}) : ms 
    where Just pm = posicaoMinhoca m 
alteraPosicao n (m:ms) (Move d) = m : alteraPosicao (n-1) ms (Move d)

-- | Função que apresenta uma certa minhoca como morta e sem posição, apenas quando a minhoca se encontra num estado inválido (fora da matriz)
listMiMorre :: NumMinhoca -> [Minhoca] -> Jogada -> [Minhoca]
listMiMorre 0 (m:ms) (Move d) = (m {vidaMinhoca = Morta, posicaoMinhoca = Nothing}) : ms
listMiMorre n (m:ms) (Move d) = m : listMiMorre (n-1) ms (Move d)

-- | Função que apresenta uma certa minhoca como morta mas com a posição atual, apenas quando ela se movimenta para a Água
alteraMorre :: NumMinhoca -> [Minhoca] -> Jogada -> [Minhoca]
alteraMorre 0 (m:ms) (Move d) = (m {vidaMinhoca = Morta, posicaoMinhoca = Just (movePosicao d pm)}) : ms
    where Just pm = posicaoMinhoca m 
alteraMorre n (m:ms) (Move d) = m : alteraMorre (n-1) ms (Move d)

-- | Função que verifica se um movimento é válido
--
-- __Regras:__
-- O índice da minhoca é válido ;
-- A minhoca está viva ;
-- A posição de destino está livre ;
-- Se o movimento da minhoca for um salto (norte, nordeste ou noroeste), a minhoca tem de estar no chão; 
-- A minhoca não se pode mover se estiver no ar.
movValido :: NumMinhoca -> Jogada -> Estado -> Bool
movValido n (Move d) e = let Just m = nMinhoca n (minhocasEstado e)
                         in indiceValido n (minhocasEstado e) && 
                            minhocaViva n e &&
                            posicaoMovLivre n (Move d) e && 
                            minhocaSalta n (Move d) e &&
                            noAr n (Move d) e

-- | Função auxiliar da função 'movValido' que verifica se o índice de uma certa minhoca é válido na lista de minhocas
indiceValido :: NumMinhoca -> [Minhoca] -> Bool
indiceValido n mis = if n <= minhocaMax mis && n>=0 then True else False

-- | Função auxiliar da função 'movValido' que calcula se a posição de destino está livre
posicaoMovLivre :: NumMinhoca -> Jogada -> Estado -> Bool
posicaoMovLivre n (Move d) e =
  case nMinhoca n (minhocasEstado e) of
    Nothing -> True
    Just m ->
      case posicaoMinhoca m of
        Nothing -> True
        Just mi -> if np == movePosicaoJanela (x,y) d mi then minhocaPodeIr np e else True
          where np = movePosicao d mi
                x = length (mapaEstado e)
                y = length (head (mapaEstado e))

minhocaPodeIr :: Posicao -> Estado -> Bool
minhocaPodeIr p e = ePosicaoMapaLivre p (mapaEstado e) && not (elem p pb) && not (elem p pm)
    where pb = posicoesBarris (objetosEstado e)
          pm = posicoesMinhocas (minhocasEstado e) 

-- | Função auxiliar de várias funções que devolve uma certa minhoca, se exisitr 
nMinhoca :: NumMinhoca -> [Minhoca] -> Maybe Minhoca
nMinhoca 0 (m:ms) = Just m
nMinhoca n (m:ms) = if n > length (m:ms) - 1 then Nothing else nMinhoca (n-1) ms 

-- | Função auxiliar da função 'movValido' que averigua se uma certa minhoca está viva
minhocaViva :: NumMinhoca -> Estado -> Bool
minhocaViva n e = if (vidaMinhoca m) == Morta then False else True
    where Just m = nMinhoca n (minhocasEstado e)

-- | Função auxiliar das funções 'minhocaSalta' e 'noAr' que devolve a posição imediatamente abaixo de uma dada posição
posicaoAbaixo :: Posicao -> Posicao
posicaoAbaixo (x,y) = (x+1,y)

-- | Função auxiliar da função 'movValido' que verifica se uma certa minhoca cumpre a condição de salto
--
-- __Regras:__
-- A minhoca salta se a direção for Norte/Nordeste/Noroeste e se estiver no chão 
minhocaSalta :: NumMinhoca -> Jogada -> Estado -> Bool
minhocaSalta n (Move d) e =
  case nMinhoca n (minhocasEstado e) of
    Nothing -> False
    Just m ->
      case posicaoMinhoca m of
        Nothing -> False
        Just pm ->
          case encontraPosicaoMatriz (posicaoAbaixo pm) (mapaEstado e) of
            Nothing -> False
            Just pa ->
              if vidaMinhoca m == Morta
                then False
                else if d == Norte || d == Nordeste || d == Noroeste
                       then if minhocaAbaixo pm e || barrilAbaixo pm e
                              then True
                              else eTerrenoOpaco pa
                       else True

-- | Função auxiliar da função 'movValido' que verifica se uma certa minhoca se encontra no ar
noAr :: NumMinhoca -> Jogada -> Estado -> Bool
noAr n j e = if ePosicaoMatrizValida (posicaoAbaixo pm) (mapaEstado e) then (pa /= Ar && pa /= Agua) || minhocaAbaixo pm e || barrilAbaixo pm e else False
  where Just m = nMinhoca n (minhocasEstado e)
        Just pm = posicaoMinhoca m
        Just pa = encontraPosicaoMatriz (posicaoAbaixo pm) (mapaEstado e)

minhocaAbaixo :: Posicao -> Estado -> Bool
minhocaAbaixo p e = elem (posicaoAbaixo p) (posicoesMinhocas (minhocasEstado e))

barrilAbaixo :: Posicao -> Estado -> Bool
barrilAbaixo p e = elem (posicaoAbaixo p) (posicoesBarris (objetosEstado e))

-- | Função que testa se um disparo efetuado é válido
--
-- __Regras:__
-- O dono do disparo é um indice de minhoca válido ;
-- A minhoca que efetua o disparo está viva ; 
-- A minhoca não tem mais do que um disparo do mesmo tipo no estado ; 
-- A minhoca tem munição do tipo de arma que usa para efetuar o disparo.
dispValido :: NumMinhoca -> Jogada -> Estado -> Bool
dispValido n (Dispara ta d) e = let Just m = nMinhoca n (minhocasEstado e)
                                in if ta /= Escavadora then indiceValido n (minhocasEstado e) && 
                                                            minhocaViva n e &&
                                                            jaTemDisparo n (Dispara ta d) e &&
                                                            municaoSufic n (Dispara ta d) e
                                                       else indiceValido n (minhocasEstado e) && 
                                                            minhocaViva n e &&
                                                            jaTemDisparo n (Dispara ta d) e &&
                                                            municaoSufic n (Dispara ta d) e &&
                                                            noAr n (Dispara ta d) e


-- | Função auxiliar da função 'dispValido' que verifica se uma minhoca tem munição suficiente para efetuar um disparo __(>0)__
municaoSufic :: NumMinhoca -> Jogada -> Estado -> Bool
municaoSufic n (Dispara ta d) e
 | ta == Jetpack = jetpackMinhoca m > 0
 | ta == Bazuca = bazucaMinhoca m > 0 
 | ta == Dinamite = dinamiteMinhoca m > 0
 | ta == Mina = minaMinhoca m > 0
 | ta == Escavadora = escavadoraMinhoca m > 0
    where Just m = nMinhoca n (minhocasEstado e)

-- | Função auxiliar da função 'dispValido' que testa se uma minhoca já tem um disparo do tipo que tenta efetuar no estado
--
-- __OBS:__ A função devolve /True/ se a minhoca poder efetuar o disparo, ou seja se __não existe__ já um disparo do mesmo tipo no estado  
jaTemDisparo :: NumMinhoca -> Jogada -> Estado -> Bool
jaTemDisparo n (Dispara ta _) e = if numDisparos ta n (objetosEstado e) == 1 then False else True