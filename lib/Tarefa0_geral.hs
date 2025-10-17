{-|
Module      : Tarefa0_geral
Description : Funções auxiliares gerais.

Módulo que define funções genéricas sobre listas e matrizes.
-}

module Tarefa0_geral where

-- * Tipos de dados

-- | Uma matriz é um conjunto de elementos a duas dimensões.
--
-- Em notação matemática, é geralmente representada por:
--
-- <<https://haslab.github.io/Teaching/LI1/2526/img/matriz.png>>
type Matriz a = [[a]]

-- | Uma posição numa matriz é dada como um par (/linha/,/colunha/).
-- As coordenadas são dois números naturais e começam com (0,0) no canto superior esquerdo, com as linhas incrementando para baixo e as colunas incrementando para a direita.
--
-- <<https://haslab.github.io/Teaching/LI1/2526/img/posicaomatriz.png>>
type Posicao = (Int,Int)

-- | A dimensão de uma matrix dada como um par (/número de linhas/,/número de colunhas/).
type Dimensao = (Int,Int)

-- | Uma direção é dada pela rosa dos ventos. Ou seja, os 4 pontos cardeais e os 4 pontos colaterais.
--
-- <<https://haslab.github.io/Teaching/LI1/2526/img/rosadosventos.jpg>>
data Direcao = Norte | Nordeste | Este | Sudeste | Sul | Sudoeste | Oeste | Noroeste
    deriving (Eq,Ord,Show,Read,Enum)

-- * Funções não-recursivas.

-- | Verifica se o indice pertence à lista.
eIndiceListaValido :: Int -> [a] -> Bool
eIndiceListaValido i l = elem i [0..(length l-1)]

-- | Calcula a dimensão de uma matriz.
--
-- __NB:__ Note que não existem matrizes de dimensão /m * 0/ ou /0 * n/, e que qualquer matriz vazia deve ter dimensão /0 * 0/.
dimensaoMatriz :: Matriz a -> Dimensao
dimensaoMatriz [] = (0,0)
dimensaoMatriz (l:ls) = (length (l:ls), length l) 

-- | Verifica se a posição pertence à matriz.
ePosicaoMatrizValida :: Posicao -> Matriz a -> Bool 
ePosicaoMatrizValida _ [] = False
ePosicaoMatrizValida (x,y) m = eIndiceListaValido x m && eIndiceListaValido y (head m)


-- | Move uma posição uma unidade no sentido de uma direção.
movePosicao :: Direcao -> Posicao -> Posicao
movePosicao d (x,y)
 | d == Norte = (x-1,y)
 | d == Nordeste = (x-1,y+1)
 | d == Este = (x,y+1)
 | d == Sudeste = (x+1,y+1)
 | d == Sul = (x+1,y)
 | d == Sudoeste = (x+1,y-1)
 | d == Oeste = (x,y-1)
 | d == Noroeste = (x-1,y-1)

-- | Versão da função 'movePosicao' que garante que o movimento não se desloca para fora de uma janela.
--
-- __NB:__ Considere uma janela retangular com origem no canto superior esquerdo definida como uma matriz. A função recebe a dimensao da janela.
movePosicaoJanela :: Dimensao -> Direcao -> Posicao -> Posicao
movePosicaoJanela (j1,j2) d (x,y) =
    let 
        j = movePosicao d (x,y)
        x1 = head (desdobra j)
        y1 = last (desdobra j)
    in if x1>=0 && x1<=(j1-1) && y1>=0 && y1<=(j2-1) then movePosicao d (x,y) else (x,y) 

desdobra :: (Int,Int) -> [Int]
desdobra p = [fst p,snd p]

-- | Converte uma posição no referencial em que a origem é no canto superior esquerdo da janela numa posição em que a origem passa a estar no centro da janela.
--
-- __NB:__ Considere posições válidas. Efetue arredondamentos como achar necessário.
origemAoCentro :: Dimensao -> Posicao -> Posicao
origemAoCentro (l,a) (x,y) = (x - div l 2, y - div a 2) 
-- | Roda um par (posição,direção) 45% para a direita.
--
-- __NB:__ Vendo um par (posição,direção) como um vector, cria um novo vetor do desto com a próxima direção da rosa dos ventos rodando para a direita.
--
-- <<https://haslab.github.io/Teaching/LI1/2526/img/rodaposicaodirecao.png>>
rodaPosicaoDirecao :: (Posicao,Direcao) -> (Posicao,Direcao)
rodaPosicaoDirecao (p,d) = (movePosicao d p,nextdir d) 

nextdir :: Direcao -> Direcao
nextdir Norte = Nordeste
nextdir Nordeste = Este
nextdir Este = Sudeste
nextdir Sudeste = Sul
nextdir Sul = Sudoeste
nextdir Sudoeste = Oeste
nextdir Oeste = Noroeste
nextdir Noroeste = Norte

-- * Funções recursivas.

-- | Devolve o elemento num dado índice de uma lista.
--
-- __NB:__ Retorna @Nothing@ se o índice não existir.
encontraIndiceLista :: Int -> [a] -> Maybe a
encontraIndiceLista i l = if (eIndiceListaValido i l) 
                              then Just (l !! i)
                              else Nothing

-- | Modifica um elemento num dado índice.
--
-- __NB:__ Devolve a própria lista se o elemento não existir.
atualizaIndiceLista :: Int -> a -> [a] -> [a]
atualizaIndiceLista _ _ [] = []
atualizaIndiceLista 0 x (h:t) = x:t
atualizaIndiceLista i x (h:t) = h : atualizaIndiceLista (i-1) x t 

-- | Devolve o elemento numa dada posição de uma matriz.
--
-- __NB:__ Retorna @Nothing@ se a posição não existir.
encontraPosicaoMatriz :: Posicao -> Matriz a -> Maybe a
encontraPosicaoMatriz (x,y) m
    | ePosicaoMatrizValida (x,y) m =
        let l = m !! x
         in Just (l !! y)
    | otherwise = Nothing

-- | Modifica um elemento numa dada posição de uma matriz.
--
-- __NB:__ Devolve a própria matriz se o elemento não existir.
atualizaPosicaoMatriz :: Posicao -> a -> Matriz a -> Matriz a
atualizaPosicaoMatriz (x,y) z m
    | ePosicaoMatrizValida (x,y) m =
        let (Just l) = encontraIndiceLista x m
            l'= atualizaIndiceLista y z l
        in atualizaIndiceLista x l' m
    | otherwise = m 

-- | Aplica uma sequência de movimentações a uma posição, pela ordem em que ocorrem na lista.
moveDirecoesPosicao :: [Direcao] -> Posicao -> Posicao
moveDirecoesPosicao [] p = p 
moveDirecoesPosicao (d:ds) p = moveDirecoesPosicao ds (movePosicao d p)

-- | Aplica a mesma movimentação a uma lista de posições.
moveDirecaoPosicoes :: Direcao -> [Posicao] -> [Posicao]
moveDirecaoPosicoes d [] = []
moveDirecaoPosicoes d (p:ps) = (movePosicao d p) : (moveDirecaoPosicoes d ps)

-- | Verifica se uma matriz é válida, no sentido em que modela um rectângulo.
--
-- __NB:__ Todas as linhas devem ter o mesmo número de colunas. 
eMatrizValida :: Matriz a -> Bool
eMatrizValida [] = True
eMatrizValida [a] = True
eMatrizValida (x1:x2:xs) = if length x1 == length x2 then eMatrizValida (x2:xs) else False 
