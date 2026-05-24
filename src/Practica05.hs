module Practica05 where

import Terminos

--Aplicar una sustitucion a un termino
apsubT :: Term -> Subst -> Term
apsubT = undefined 

--Funcion auxiliar para aplicar la sustitucion a una lista de terminos
aplicarLista :: [Term] -> Subst -> [Term]
aplicarLista = undefined 

--Funcion que elimina los pares que son de la forma x=x
simpSus :: Subst -> Subst
simpSus = undefined

--Funcion que calcula la composicion de dos sustituciones
compSus :: Subst -> Subst -> Subst
compSus = undefined

--Funcion que devuelve un umg de dos terminos, si es que lo hay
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


--Funcion que devuelve un unificador de dos términos funcionales, si es que lo hay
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


--Funcion que devuelve un umg de una lista de termino, si es que lo hay
unificaConj :: [Term] -> [Subst]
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

-- Funciones Aux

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