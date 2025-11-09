{-|
Module      : Tarefa1
Description : Validação de estados.

Módulo para a realização da Tarefa 1 de LI1\/LP1 em 2025\/26.
-}
module Tarefa1 where

import Labs2025
import Tarefa0_2025

-- | Função principal da Tarefa 1. Recebe um estado e retorna se este é válido ou não.
validaEstado :: Estado -> Bool
validaEstado e = mapaValido m && objetosValido o mi m && minhocaValida o mi m
        where m = mapaEstado e
              o = objetosEstado e
              mi = minhocasEstado e

-- | Função que verifica se o mapa é valido 
--
-- __Regras:__
-- O mapa não pode ser vazio ;
-- Todas as linhas têm de ter omesmo número de colunas. 
mapaValido :: Mapa -> Bool
mapaValido [] = False
mapaValido (x:xs) = if x == [] then False else eMatrizValida (x:xs)

-- | Função que verifica se cada objeto é valido
objetosValido :: [Objeto] -> [Minhoca] -> Mapa -> Bool
objetosValido obs mis m = a2 obs m && b2 obs mis && c2 obs mis

-- | Função auxiliar que verifica se cada objeto tem uma posição válida e livre 
--
-- __Regras:__
-- Os barris têm que ter uma posição válida e livre ; 
-- Os Disparos (exceto a Bazuca) têm de ter uma posição válida e livre ;  
-- A Bazuca pode perfurar um terreno opaco na superfície, apenas se a posição anterior dada a direção do projétil não for também um terreno opaco.
a2 :: [Objeto] -> Mapa -> Bool
a2 [] _ = True
a2 (o:os) m
 | eBarril o == True = if ePosicaoMatrizValida (posicaoBarril o) m && ePosicaoMapaLivre (posicaoBarril o) m then a2 os m else False
 | tipoDisparo o == Bazuca && ePosicaoMatrizValida pa m = if ePosicaoMatrizValida (posicaoDisparo o) m then if eTerrenoOpaco te == True then if eTerrenoOpaco ta then False else True else True else False
 | tipoDisparo o == Bazuca && ePosicaoMatrizValida pa m == False = True 
 | otherwise = if ePosicaoMatrizValida (posicaoDisparo o) m && ePosicaoMapaLivre (posicaoDisparo o) m then a2 os m else False
        where Just te = encontraPosicaoMatriz (posicaoDisparo o) m 
              pa = posicaoAnterior (posicaoDisparo o) (direcaoDisparo o)
              Just ta = encontraPosicaoMatriz pa m

-- | Função auxiliar da função 'a2' que devolve a posição anterior dada uma posição e uma direção
posicaoAnterior :: Posicao -> Direcao -> Posicao
posicaoAnterior (x,y) d 
 | d == Norte = (x+1,y)
 | d == Nordeste = (x+1,y-1)
 | d == Este = (x,y-1)
 | d == Sudeste = (x-1,y-1)
 | d == Sul = (x-1,y)
 | d == Sudoeste = (x-1,y+1)
 | d == Oeste = (x,y+1)
 | d == Noroeste = (x+1,y+1)

-- | Função auxiliar que verifica se a posição de um certo objeto é valida 
b2 :: [Objeto] -> [Minhoca] -> Bool
b2 obs mis = ib2 obs mis && iib2 obs obs 

-- | Função auxiliar da função 'b2' que verifica se a posição de um barril não contém outro barril nem uma minhoca 
ib2 :: [Objeto] -> [Minhoca] -> Bool
ib2 obs mis = barrisSozinhos obs && barrilSemMinhoca obs mis

-- | Função auxiliar da função 'b2' que averigua se a posição de uma mina ou de uma dinamite não se encontra ocupada por um barril 
iib2 :: [Objeto] -> [Objeto] -> Bool
iib2 [] _ = True
iib2 (o1:os1) obs2 
 | eBarril o1 = iib2 os1 obs2
 | tipoDisparo o1 == Mina || tipoDisparo o1 == Dinamite = if elem (posicaoDisparo o1) (posicoesBarris obs2) then False else iib2 os1 obs2
 | tipoDisparo o1 /= Mina && tipoDisparo o1 /= Dinamite = iib2 os1 obs2

-- | Função auxiliar da função 'iib2' que extrai todos os barris numa lista de objetos
posicoesBarris :: [Objeto] -> [Posicao]
posicoesBarris [] = []
posicoesBarris (o:os) = if eBarril o then posicaoBarril o : posicoesBarris os else posicoesBarris os

-- | Função auxiliar da função 'ib2' que averigua se não existem dois barris na mesma posição
barrisSozinhos :: [Objeto] -> Bool
barrisSozinhos [] = True
barrisSozinhos (o:os) 
 | eBarril o = if elem (posicaoBarril o) (posicoesBarris os) then False else barrisSozinhos os 
 | otherwise = barrisSozinhos os

-- | Função auxiliar da função 'ib2' que averigua se um barril não está na mesma posição que uma minhoca
barrilSemMinhoca :: [Objeto] -> [Minhoca] -> Bool
barrilSemMinhoca [] _ = True
barrilSemMinhoca (o:os) mis
 | eBarril o = if elem (posicaoBarril o) (posicoesMinhocas mis) then False else barrilSemMinhoca os mis
 | otherwise = barrilSemMinhoca os mis

-- | Função auxiliar que verifica se um certo disparo é valido ou não
c2 :: [Objeto] -> [Minhoca] -> Bool
c2 obs mis = ic2 obs && iic2 obs && iiic2 obs mis

-- | Função auxiliar da função 'c2' que verifica que armas que têm efeito instantâneo (Jetpack e Escavadora) não podem ser disparos
ic2 :: [Objeto] -> Bool
ic2 [] = True
ic2 (o:os) 
 | eBarril o == True = ic2 os
 | otherwise = if tipoDisparo o == Jetpack || tipoDisparo o == Escavadora then False else ic2 os

-- | Função auxiliar da função 'c2' que averigua o tempo do disparo de acordo com o tipo de arma
--
-- __Regras:__
-- A Bazuca não pode ter tempo ;
-- A Mina não pode ter tempo, ou se tiver, tem que ser entre um inteiro entre 0 e 2 ;
-- A Dinamite pode ter um tempo que tem de ser um inteiro entre 0 e 4.
iic2 :: [Objeto] -> Bool
iic2 [] = True
iic2 (o:os) 
 | eBarril o == True = iic2 os
 | tipoDisparo o == Bazuca = if tempoDisparo o /= Nothing then False else iic2 os
 | tipoDisparo o == Mina = if (tempoDisparo o == Nothing) || (tp >= 0 && tp <= 2) then iic2 os else False
 | tipoDisparo o == Dinamite = if tempoDisparo o == Nothing then False else if tp  >= 0 && tp <= 4 then iic2 os else False
        where Just tp = tempoDisparo o

-- | Função auxiliar da função 'c2' que verifica que o dono do disparo é um índice válido e que o mesmo dono não pode ter mais do que um disparo de cada tipo ao mesmo tempo
iiic2 :: [Objeto] -> [Minhoca] -> Bool
iiic2 [] _ = True
iiic2 (o:os) mis
 | eBarril o == True = iiic2 os mis
 | otherwise = if donoDisparo o <= minhocaMax mis && numDisparos tp dp (o:os) >= 0 && numDisparos tp dp (o:os) < 2 then iiic2 os mis else False 
        where tp = tipoDisparo o
              dp = donoDisparo o

-- | Função auxiliar da função 'iiic2' que retorna o último índice possível numa lista de minhocas
minhocaMax :: [Minhoca] -> Int
minhocaMax mis = (length mis) - 1 

-- | Função auxiliar da função 'iiic2' que retorna o número de disparos de um determinado tipo de um determinado dono
numDisparos :: TipoArma -> NumMinhoca -> [Objeto] -> Int
numDisparos _ _ [] = 0
numDisparos ta i (o:os)
 | eBarril o == True || dp /= i || tp /= ta && dp == i = numDisparos ta i os
 | tp == ta && dp == i = 1 + numDisparos ta i os
        where tp = tipoDisparo o
              dp = donoDisparo o

-- | Função que verifica se cada minhoca é válida
minhocaValida :: [Objeto] -> [Minhoca] -> Mapa -> Bool
minhocaValida o m mapa = a3 m mapa &&  
                         b3 m o &&
                         c3 m mapa &&
                         d3 m &&
                         e3 m 

-- | Função auxiliar que verifica que cada minhoca tem uma posição válida e livre ou nenhuma posição                       
a3 :: [Minhoca] -> Mapa -> Bool
a3 [] _ = True
a3 (m:ms) mapa 
 | posicaoMinhoca m == Nothing = a3 ms mapa
 | otherwise = if (ePosicaoMapaLivre p mapa && ePosicaoMatrizValida p mapa) then a3 ms mapa else False
        where Just p = posicaoMinhoca m

-- | Função auxiliar da função 'b3' que averigua que não existem duas minhocas na mesma posição
minhocasSozinhas :: [Minhoca] -> Bool
minhocasSozinhas [] = True
minhocasSozinhas (m:ms) 
 | posicaoMinhoca m == Nothing = minhocasSozinhas ms
 | otherwise = if elem pm1 pmT == True then False else minhocasSozinhas ms  
        where Just pm1 = posicaoMinhoca m
              pmT = posicoesMinhocas (ms)

-- | Função auxiliar que averigua que se a posição de uma certa minhoca existir, então também é livre no estado (tem que ser livre no mapa e não se encontra na mesma posição que um barril ou outra minhoca)
b3 :: [Minhoca] -> [Objeto] -> Bool
b3 m o = minhocasSozinhas m && barrilSemMinhoca o m

-- | Função auxiliar que verifica que uma minhoca está morta quando não tem posição ou quando se encontra na água
c3 :: [Minhoca] -> Mapa -> Bool
c3 [] _ = True
c3 (m:ms) mapa 
     | posicaoMinhoca m == Nothing = if vidaMinhoca m == Morta then c3 ms mapa else False
     | otherwise = if t == Agua then if vidaMinhoca m == Morta then c3 ms mapa else False else c3 ms mapa
          where Just p = posicaoMinhoca m  
                Just t = encontraPosicaoMatriz p mapa                                                

-- | Função auxiliar que averigua que a vida de uma minhoca é um inteiro entre 0 e 100
d3 :: [Minhoca] -> Bool
d3 [] = True
d3 (m:ms) = if vidaMinhoca m == Morta 
       then d3 ms
       else let (Viva n) = vidaMinhoca m 
            in n >= 0 && n <= 100 && d3 ms 
               
-- | Função auxiliar que verifica que a quantidade de munições das armas é um número inteiro maior ou igual a 0
e3 :: [Minhoca] -> Bool
e3 [] = True
e3 (m:ms) = if jetpackMinhoca m >= 0 &&
               escavadoraMinhoca m >= 0 &&
               bazucaMinhoca m >= 0 &&
               dinamiteMinhoca m >= 0 &&
               minaMinhoca m >= 0 
            then e3 ms
            else False