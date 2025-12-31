module Eventos where

import Graphics.Gloss.Relative

import Worms

import Labs2025

import Tarefa2

import Tarefa1

-- | Função que altera o estado do jogo no Gloss.
reageEventos :: Event -> Worms -> Worms
reageEventos e w = case tela w of 
                    Menu _    -> reageEventosMenu e w
                    Jogo      -> reageEventosJogo e w
                    TutorialM -> reageEventosTutorial e w 
reageEventos _ w = w

reageEventosJogo :: Event -> Worms -> Worms
reageEventosJogo (EventKey (SpecialKey k) Down _ _) w = w {teclas = (teclas w) ++ [k]}
reageEventosJogo (EventKey (SpecialKey k) up _ _) w = w {teclas = delete k (teclas w)}
reageEventosJogo (EventKey (Char '1') Down _ _ ) w = if arma w == Nothing then w {minSelect = iNovo} else w {arma = Nothing} 
    where m = minSelect w 
          iNovo = selecionaMinhoca (estado w) m
reageEventosJogo (EventKey (Char '2') Down _ _ ) w = w {arma = proximaArma (arma w)} 
reageEventosJogo (EventKey (Char 'm') Down _ _ ) w = w {tela = Menu Play} 
reageEventosJogo _ w = w

delete :: Eq a => a -> [a] -> [a]
delete _ [] = []
delete a (m:ms) = if a == m then ms else m : (delete a ms)

selecionaMinhoca :: Estado -> NumMinhoca -> NumMinhoca
selecionaMinhoca e n = if iNovo > iMax then 0 else iNovo 
    where iMax = minhocaMax (minhocasEstado e)
          iNovo = n + 1 

proximaArma :: Maybe TipoArma -> Maybe TipoArma
proximaArma tp = case tp of 
    Nothing         -> Just Jetpack
    Just Jetpack    -> Just Escavadora
    Just Escavadora -> Just Bazuca
    Just Bazuca     -> Just Dinamite
    Just Dinamite   -> Just Mina
    Just Mina       -> Just Jetpack

reageEventosMenu :: Event -> Worms -> Worms
reageEventosMenu (EventKey (SpecialKey KeyDown) Down _ _) w = case tela w of
                                                               Menu op -> w {tela = Menu (proximaOpcao op)}
                                                               _       -> w
reageEventosMenu (EventKey (SpecialKey KeyUp) Down _ _) w = case tela w of
                                                             Menu op -> w {tela = Menu (opcaoAnterior op)}
                                                             _       -> w

reageEventosMenu (EventKey (SpecialKey KeyEnter) Down _ _) w = case tela w of 
                                                                Menu Play     -> w {tela = Jogo}
                                                                Menu Tutorial -> w {tela = TutorialM}
                                                                _         -> w
reageEventosMenu _ w = w 

reageEventosTutorial :: Event -> Worms -> Worms
reageEventosTutorial (EventKey (Char 'm') Down _ _ ) w = w {tela = Menu Play}  
reageEventosTutorial _ w = w

proximaOpcao :: OpcaoMenu -> OpcaoMenu
proximaOpcao Play = Tutorial
proximaOpcao Tutorial = Exit
proximaOpcao Exit = Play

opcaoAnterior :: OpcaoMenu -> OpcaoMenu
opcaoAnterior Play = Exit
opcaoAnterior Tutorial = Play
opcaoAnterior Exit = Tutorial
