{-|
Module      : Tarefa3
Description : Avançar tempo do jogo.

Módulo para a realização da Tarefa 3 de LI1\/LP1 em 2025\/26.
-}

module Tarefa3 where

import Data.Either

import Labs2025

import Tarefa2

import Tarefa1

import Tarefa0_2025 

type Dano = Int
type Danos = [(Posicao,Dano)]

-- | Função principal da Tarefa 3. Avanço o estado do jogo um tick.
avancaEstado :: Estado -> Estado
avancaEstado e@(Estado mapa objetos minhocas) = foldr aplicaDanos e' danoss
    where
    minhocas' = map (uncurry $ avancaMinhoca e) (zip [0..] minhocas)
    (objetos',danoss) = partitionEithers $ map (uncurry $ avancaObjeto $ e { minhocasEstado = minhocas' }) (zip [0..] objetos)
    e' = Estado mapa objetos' minhocas'

-- | Para um dado estado, dado o índice de uma minhoca na lista de minhocas e o estado dessa minhoca, retorna o novo estado da minhoca no próximo tick.
avancaMinhoca :: Estado -> NumMinhoca -> Minhoca -> Minhoca
avancaMinhoca e i m
 | posicaoMinhoca mi == Nothing = mi {posicaoMinhoca = Nothing, vidaMinhoca = Morta}
 | vidaMinhoca mi == Viva 0 = if eLivreSemDisparo pa e then mi {posicaoMinhoca = Just pa, vidaMinhoca = Morta} else mi {vidaMinhoca = Morta}
 | eLivreSemDisparo pa e = if t == Agua then mi {posicaoMinhoca = Just pa, vidaMinhoca = Morta} else mi {posicaoMinhoca = Just pa}
 | otherwise = if ePosicaoMatrizValida pa (mapaEstado e) then mi else mi {posicaoMinhoca = Nothing, vidaMinhoca = Morta}
    where Just mi = nMinhoca i (minhocasEstado e)
          Just pm = posicaoMinhoca mi
          pa = posicaoAbaixo pm 
          Just t = encontraPosicaoMatriz pa (mapaEstado e)

-- | Para um dado estado, dado o índice de um objeto na lista de objetos e o estado desse objeto, retorna o novo estado do objeto no próximo tick ou, caso o objeto expluda, uma lista de posições afetadas com o dano associado.
avancaObjeto :: Estado -> NumObjeto -> Objeto -> Either Objeto Danos
avancaObjeto e i o
 | eBarril o = avancaBarril e i o
 | td == Mina = avancaMina e i o
 | td == Bazuca = avancaBazuca e i o
 | td == Dinamite = avancaDinamite e i o
    where td = tipoDisparo o

-- | Função que devolve o resultado da passagem de um tick num Barril
avancaBarril :: Estado -> NumObjeto -> Objeto -> Either Objeto Danos
avancaBarril e i o = if explodeBarril o then Right (danosBarril o (mapaEstado e)) else if condicao1 then Left o else Left (o {explodeBarril = True})
    where pa = posicaoAbaixo (posicaoBarril o)
          condicao1 = ePosicaoEstadoLivre pa e == False && ePosicaoMatrizValida pa (mapaEstado e)

-- | Função que devolve o resultado da passagem de um tick numa Mina
avancaMina :: Estado -> NumObjeto -> Objeto -> Either Objeto Danos
avancaMina e i o
 | not (ePosicaoMatrizValida pa (mapaEstado e)) = Right [] 
 | tempoDisparo o == Nothing = if ativaMina 0 o ds (minhocasEstado e) (mapaEstado e) then Left (o {direcaoDisparo = Norte,tempoDisparo = Just 2}) else if eLivreSemDisparo pa e == False && ePosicaoMatrizValida pa (mapaEstado e) then Left (o {direcaoDisparo = Norte}) else if ePosicaoMatrizValida pa (mapaEstado e) then Left (o {direcaoDisparo = Norte, posicaoDisparo = pa}) else Right []
 | td == 0 = if ePosicaoMatrizValida pa (mapaEstado e) then Right ds else Right []
 | otherwise = if eLivreSemDisparo pa e == False && ePosicaoMatrizValida pa (mapaEstado e) then Left (o {direcaoDisparo = Norte, tempoDisparo = (Just (td -1))}) else if ePosicaoMatrizValida pa (mapaEstado e) then Left (o {direcaoDisparo = Norte, posicaoDisparo = pa,tempoDisparo = (Just (td -1))}) else Right []
    where pa = posicaoAbaixo (posicaoDisparo o)
          Just td = tempoDisparo o
          ds = danosMina o (mapaEstado e)

-- | Função que verifica se uma Mina é ativada (começa a contagem regressiva)
ativaMina :: Int -> Objeto -> Danos -> [Minhoca] -> Mapa -> Bool
ativaMina _ _ _ [] _ = False
ativaMina i o ds (m:ms) ma
 | posicaoMinhoca m == Nothing = ativaMina (i+1) o ds ms ma
 | elem pm ad = if nm == donoDisparo o then ativaMina (i+1) o ds ms ma else True
 | otherwise = ativaMina (i+1) o ds ms ma
    where ad = posicoesDanos (danosMina o ma)
          nm = [0..] !! i
          Just pm = posicaoMinhoca m

-- | Função auxiliar da função 'ativaMina' que devolve a área coberta por uma lista de danos
posicoesDanos :: Danos -> [Posicao]
posicoesDanos [] = []
posicoesDanos (d:ds) = (fst d) : posicoesDanos ds

-- | Função que devolve o resultado da passagem de um tick numa Bazuca
avancaBazuca :: Estado -> NumObjeto -> Objeto -> Either Objeto Danos
avancaBazuca e i o
 | eLivreSemDisparo pd e = if ePosicaoMatrizValida ps (mapaEstado e) then Left (o {posicaoDisparo = movePosicao (direcaoDisparo o) pd}) else Right []
 | otherwise = Right (danosBazuca o (mapaEstado e))
    where pd = posicaoDisparo o
          ps = movePosicao (direcaoDisparo o) pd

-- | Função que averigua se uma posição está "livre" no estado
--
-- __OBS:__ Dizemos "livre" pois a função considera livre ter um disparo nessa posição 
eLivreSemDisparo :: Posicao -> Estado -> Bool
eLivreSemDisparo p e = if ePosicaoMapaLivre p (mapaEstado e) && elem p (posicoesBarris (objetosEstado e)) == False && elem p (posicoesMinhocas (minhocasEstado e)) == False then True else False 

-- | Função que devolve o resultado da passagem de um tick numa Dinamite
avancaDinamite :: Estado -> NumObjeto -> Objeto -> Either Objeto Danos 
avancaDinamite e i o
 | td <= 4 && td > 0 = if mv == Right [] then Right [] else mv
 | td == 0 = Right (danosDinamite o (mapaEstado e))
    where Just td = tempoDisparo o
          mv = moveDinamite o e

-- | Função auxiliar da funão 'avançaDinamite' que tem em conta todos os casos de movimentação de uma Dinamite
moveDinamite :: Objeto -> Estado -> Either Objeto Danos
moveDinamite o e
 | dd == Norte = if condicao2 then Left (o {tempoDisparo = (Just(td - 1))}) else if ePosicaoMatrizValida pa (mapaEstado e) then Left (o {posicaoDisparo = pa ,tempoDisparo = Just(td-1)}) else Right []
 | dd == Sul = if condicao2 then Left (o {direcaoDisparo = Norte, tempoDisparo = (Just(td - 1))}) else if ePosicaoMatrizValida pa (mapaEstado e) then Left (o {direcaoDisparo = Norte, posicaoDisparo = pa ,tempoDisparo = Just(td-1)}) else Right []
 | dd == Oeste = if condicao4 then
                    if condicao2 then
                        Left (o {tempoDisparo = (Just(td - 1)),direcaoDisparo = Norte}) else if ePosicaoMatrizValida pa (mapaEstado e) then Left (o {posicaoDisparo = pa,direcaoDisparo = Norte,tempoDisparo = (Just(td - 1))}) else Right []
                else if ePosicaoMatrizValida pes (mapaEstado e) then Left (o {posicaoDisparo = pes,direcaoDisparo = lastdir dd,tempoDisparo = (Just(td - 1))}) else Right []
 | dd == Este = if condicao3 then
                    if condicao2 then
                        Left (o {tempoDisparo = (Just(td - 1)),direcaoDisparo = Norte}) else if ePosicaoMatrizValida pa (mapaEstado e) then Left (o {posicaoDisparo = pa,direcaoDisparo = Norte,tempoDisparo = (Just(td - 1))}) else Right []
                else if ePosicaoMatrizValida pds (mapaEstado e) then Left (o {posicaoDisparo = pds,direcaoDisparo = nextdir dd,tempoDisparo = (Just(td - 1))}) else Right []
 | dd == Nordeste ||
   dd == Sudeste = if condicao1 then 
                      if condicao2 then
                         Left (o {tempoDisparo = (Just(td - 1)),direcaoDisparo = Norte}) else if ePosicaoMatrizValida pa (mapaEstado e) then Left (o {posicaoDisparo = pa,direcaoDisparo = Norte,tempoDisparo = (Just(td - 1))}) else Right []
                  else if ePosicaoMatrizValida ps (mapaEstado e) then Left (o {posicaoDisparo = ps,direcaoDisparo = nextdir dd,tempoDisparo = (Just(td - 1))}) else Right []
 | otherwise = if condicao1 then 
                      if condicao2 then
                         Left (o {tempoDisparo = (Just(td - 1)),direcaoDisparo = Norte}) else if ePosicaoMatrizValida pa (mapaEstado e) then Left (o {posicaoDisparo = pa,direcaoDisparo = Norte,tempoDisparo = (Just(td - 1))}) else Right []
                  else if ePosicaoMatrizValida ps (mapaEstado e) then Left (o {posicaoDisparo = ps,direcaoDisparo = lastdir dd,tempoDisparo = (Just(td - 1))}) else Right []
    where dd = direcaoDisparo o
          pd = posicaoDisparo o
          Just td = tempoDisparo o
          ps = movePosicao dd pd
          pa = posicaoAbaixo pd
          pds = movePosicao (nextdir dd) pd
          pes = movePosicao (lastdir dd) pd
          condicao1 = eLivreSemDisparo ps e == False && ePosicaoMatrizValida ps (mapaEstado e) -- Condição para a posição seguinte, tendo em conta a direção que leva
          condicao2 = eLivreSemDisparo pa e == False && ePosicaoMatrizValida pa (mapaEstado e) -- Condição para a posição inferior á que é tida em conta
          condicao3 = eLivreSemDisparo pds e == False && ePosicaoMatrizValida pds (mapaEstado e) -- Condição para a posição seguinte, tendo em conta o movimento parabólico que toma á direita
          condicao4 = eLivreSemDisparo pes e == False && ePosicaoMatrizValida pes (mapaEstado e) --  -- Condição para a posição seguinte, tendo em conta o movimento parabólico que toma á esquerda

-- | Função auxiliar da função 'moveDinamite' que devolve a direção rodando 45º á esquerda
lastdir :: Direcao -> Direcao
lastdir Noroeste = Oeste
lastdir Oeste = Sudoeste
lastdir Sudoeste = Sul

-- | Para uma lista de posições afetadas por uma explosão, recebe um estado e calcula o novo estado em que esses danos são aplicados.
aplicaDanos :: Danos -> Estado -> Estado
aplicaDanos [] e = e
aplicaDanos (d:ds) e = eSemMinhocas {minhocasEstado = danosNasMinhocas (minhocasEstado e) (d:ds) (mapaEstado e)}
    where eDestruido = e {mapaEstado = (destroiPosicao (fst d) (mapaEstado e))}
          eSemMinhocas = aplicaDanos ds eDestruido

-- | Função auxiliar da função 'aplicaDanos' que devolve o efeito de uma explosão na vida de uma lista de minhocas
danosNasMinhocas :: [Minhoca] -> Danos -> Mapa -> [Minhoca]
danosNasMinhocas [] ds ma = []
danosNasMinhocas (m:ms) ds ma
 | posicaoMinhoca m == Nothing || vidaMinhoca m == Morta = m : danosNasMinhocas ms ds ma -- Minhoca sem posição ou morta não sofre dano
 | (vm - d) < 0 = (m{vidaMinhoca = Morta}) : danosNasMinhocas ms ds ma -- O dano que recebe é maior que a sua vida, portanto morre
 | otherwise = (m{vidaMinhoca = Viva (vm-d)}) : danosNasMinhocas ms ds ma -- Retira o dano sofrido á sua vida
    where Just pm = posicaoMinhoca m
          d = posicaoDano pm ds
          Viva vm = vidaMinhoca m

-- | Função auxiliar da função 'danosNasMinhocas' que dada uma posição e uma explosão devolve o dano que uma minhoca nessa posição irá sofrer
posicaoDano :: Posicao -> Danos -> Dano
posicaoDano pi [] = 0
posicaoDano pi ((p,d):ds) = if pi == p then d else posicaoDano pi ds  

-- | Danos causados pela explosão de uma Mina
danosMina :: Objeto -> Mapa -> Danos
danosMina o m 
 | ePosicaoMatrizValida dm m = [((movePosicao Norte dm),10),
                                ((movePosicao Este dm),10),
                                ((movePosicao Sul dm),10),
                                ((movePosicao Oeste dm),10),
                                (dm,30)]
 | otherwise = []
    where dm = posicaoDisparo o

-- | Danos causados pela explosão de um Barril
danosBarril :: Objeto ->  Mapa -> Danos
danosBarril o m 
 | ePosicaoMatrizValida dbr m = [((moveDirecoesPosicao [Oeste,Oeste] dbr),10),
                                ((moveDirecoesPosicao [Norte,Norte] dbr),10),
                                ((moveDirecoesPosicao [Este,Este] dbr),10),
                                ((moveDirecoesPosicao [Sul,Sul] dbr),10),
                                ((movePosicao Noroeste dbr),20),
                                ((movePosicao Nordeste dbr),20),
                                ((movePosicao Sudeste dbr),20),
                                ((movePosicao Sudoeste dbr),20),
                                ((movePosicao Oeste dbr),30),
                                ((movePosicao Norte dbr),30),
                                ((movePosicao Este dbr),30),
                                ((movePosicao Sul dbr),30),
                                (dbr,50)]
 | otherwise = []
    where dbr = posicaoBarril o

-- | Danos causados pela explosão de uma Bazuca
danosBazuca :: Objeto ->  Mapa -> Danos
danosBazuca o m 
 | ePosicaoMatrizValida dbz m = [((moveDirecoesPosicao [Oeste,Oeste] dbz),10),
                                ((moveDirecoesPosicao [Norte,Norte] dbz),10),
                                ((moveDirecoesPosicao [Este,Este] dbz),10),
                                ((moveDirecoesPosicao [Sul,Sul] dbz),10),
                                ((movePosicao Noroeste dbz),20),
                                ((movePosicao Nordeste dbz),20),
                                ((movePosicao Sudeste dbz),20),
                                ((movePosicao Sudoeste dbz),20),
                                ((movePosicao Oeste dbz),30),
                                ((movePosicao Norte dbz),30),
                                ((movePosicao Este dbz),30),
                                ((movePosicao Sul dbz),30),
                                (dbz,50)]
 | otherwise = []
    where dbz = posicaoDisparo o

-- | Danos causados pela explosão de uma Dinamite
danosDinamite :: Objeto -> Mapa -> Danos
danosDinamite o m 
 | ePosicaoMatrizValida dd m = [((moveDirecoesPosicao [Oeste,Oeste,Oeste] dd),10),
                                ((moveDirecoesPosicao [Norte,Norte,Norte] dd),10),
                                ((moveDirecoesPosicao [Este,Este,Este] dd),10),
                                ((moveDirecoesPosicao [Sul,Sul,Sul] dd),10),
                                ((moveDirecoesPosicao [Noroeste,Noroeste] dd),10),
                                ((moveDirecoesPosicao [Nordeste,Nordeste] dd),10),
                                ((moveDirecoesPosicao [Sudeste,Sudeste] dd),10),
                                ((moveDirecoesPosicao [Sudoeste,Sudoeste] dd),10),
                                ((moveDirecoesPosicao [Noroeste,Norte] dd),20),
                                ((moveDirecoesPosicao [Nordeste,Norte] dd),20),
                                ((moveDirecoesPosicao [Sudeste,Sul] dd),20),
                                ((moveDirecoesPosicao [Sudoeste,Sul] dd),20),
                                ((moveDirecoesPosicao [Noroeste,Oeste] dd),20),
                                ((moveDirecoesPosicao [Nordeste,Este] dd),20),
                                ((moveDirecoesPosicao [Sudeste,Este] dd),20),
                                ((moveDirecoesPosicao [Sudoeste,Oeste] dd),20),
                                ((moveDirecoesPosicao [Oeste,Oeste] dd),30),
                                ((moveDirecoesPosicao [Norte,Norte] dd),30),
                                ((moveDirecoesPosicao [Este,Este] dd),30),
                                ((moveDirecoesPosicao [Sul,Sul] dd),30),
                                ((movePosicao Noroeste dd),40),
                                ((movePosicao Nordeste dd),40),
                                ((movePosicao Sudeste dd),40),
                                ((movePosicao Sudoeste dd),40),
                                ((movePosicao Oeste dd),50),
                                ((movePosicao Norte dd),50),
                                ((movePosicao Este dd),50),
                                ((movePosicao Sul dd),50),
                                (dd,70)]
 | otherwise = []
    where dd = posicaoDisparo o