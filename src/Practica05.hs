module Practica05 where

import Terminos

-- Aplica una sustitucion a un termino
apsubT :: Term -> Subst -> Term
apsubT (Var nombre) s = buscar nombre s (Var nombre)
apsubT (Fun f args) s = Fun f (aplicarLista args s)

-- Aplica una sustitucion a una lista de terminos
aplicarLista :: [Term] -> Subst -> [Term]
aplicarLista [] _ = []
aplicarLista (t : resto) s = apsubT t s : aplicarLista resto s

-- Elimina pares triviales de la forma x := x
simpSus :: Subst -> Subst
simpSus [] = []
simpSus ((nombre, t) : resto)
    | t == Var nombre = simpSus resto
    | otherwise       = (nombre, t) : simpSus resto

-- Composicion de dos sustituciones
compSus :: Subst -> Subst -> Subst
compSus s1 s2 = simpSus (concatenar parte1 parte2)
  where
    parte1 = aplicarS2 s1 s2
    parte2 = filtrarNuevos s2 (dominio s1)

-- Devuelve un umg de dos terminos, o lista vacia si no son unificables
unifica :: Term -> Term -> [Subst]
unifica (Var nombre) t2
    | Var nombre == t2 = [[]]
    | ocurre nombre t2 = []
    | otherwise        = [[(nombre, t2)]]
unifica t1 (Var nombre)
    | t1 == Var nombre = [[]]
    | ocurre nombre t1 = []
    | otherwise        = [[(nombre, t1)]]
unifica (Fun f args1) (Fun g args2)
    | f /= g                    = []
    | mismaLongitud args1 args2 = unificaListas args1 args2
    | otherwise                 = []

-- Unifica dos listas de terminos componente a componente
unificaListas :: [Term] -> [Term] -> [Subst]
unificaListas [] [] = [[]]
unificaListas [] _  = []
unificaListas _ []  = []
unificaListas (s : ss) (r : rs) =
    case unifica s r of
        [] -> []
        (mu1 : _) ->
            case unificaListas (aplicarLista ss mu1) (aplicarLista rs mu1) of
                []        -> []
                (mu2 : _) -> [compSus mu1 mu2]

-- Devuelve un umg para una lista de terminos
unificaConj :: [Term] -> [Subst]
unificaConj []                = [[]]
unificaConj [_]               = [[]]
unificaConj (t1 : t2 : resto) =
    case unifica t1 t2 of
        [] -> []
        (mu1 : _) ->
            case unificaConj (aplicarLista (t2 : resto) mu1) of
                []        -> []
                (mu2 : _) -> [compSus mu1 mu2]

-- Funciones auxiliares

buscar :: Nombre -> Subst -> Term -> Term
buscar _ [] porDefecto = porDefecto
buscar nombre ((x, t) : resto) porDefecto
    | nombre == x = t
    | otherwise   = buscar nombre resto porDefecto

concatenar :: [a] -> [a] -> [a]
concatenar [] ys       = ys
concatenar (x : xs) ys = x : concatenar xs ys

dominio :: Subst -> [Nombre]
dominio []                    = []
dominio ((nombre, _) : resto) = nombre : dominio resto

estaEn :: Nombre -> [Nombre] -> Bool
estaEn _ [] = False
estaEn nombre (x : resto)
    | nombre == x = True
    | otherwise   = estaEn nombre resto

aplicarS2 :: Subst -> Subst -> Subst
aplicarS2 [] _ = []
aplicarS2 ((nombre, t) : resto) s2 =
    (nombre, apsubT t s2) : aplicarS2 resto s2

filtrarNuevos :: Subst -> [Nombre] -> Subst
filtrarNuevos [] _ = []
filtrarNuevos ((nombre, t) : resto) dom
    | estaEn nombre dom = filtrarNuevos resto dom
    | otherwise         = (nombre, t) : filtrarNuevos resto dom

ocurre :: Nombre -> Term -> Bool
ocurre nombre (Var y)      = nombre == y
ocurre nombre (Fun _ args) = ocurreEnLista nombre args

ocurreEnLista :: Nombre -> [Term] -> Bool
ocurreEnLista _ [] = False
ocurreEnLista nombre (t : resto)
    | ocurre nombre t = True
    | otherwise       = ocurreEnLista nombre resto

mismaLongitud :: [a] -> [b] -> Bool
mismaLongitud [] []           = True
mismaLongitud [] _            = False
mismaLongitud _ []            = False
mismaLongitud (_ : xs) (_ : ys) = mismaLongitud xs ys
