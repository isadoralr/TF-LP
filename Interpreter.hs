module Interpreter where

import Lexer
import Parser

subst :: Expr -> Id -> Expr -> Expr 
subst (Var y) x v 
  | x == y    = v 
  | otherwise = Var y
subst (App e1 e2) x v = App (subst e1 x v) (subst e2 x v) 
subst (Lam y t body) x v 
  | x == y = Lam y t body 
  | otherwise = Lam y t (subst body x v)
subst (Sum e1 e2) x v = Sum (subst e1 x v) (subst e2 x v)
subst (Mult e1 e2) x v = Mult (subst e1 x v) (subst e2 x v)
subst (Equal e1 e2) x v = Equal (subst e1 x v) (subst e2 x v)
subst (If e1 e2 e3) x v = If (subst e1 x v) (subst e2 x v) (subst e3 x v)

-- no let é parecido com o Lam: se o let cria uma variavel com o mesmo nome (y == x),
-- dentro do corpo vale a variavel nova, então não substitui no e2, só no e1
subst (Let y e1 e2) x v
  | x == y    = Let y (subst e1 x v) e2
  | otherwise = Let y (subst e1 x v) (subst e2 x v)

-- listas: só vai substituindo dentro de cada pedaço
subst (Cons e1 e2) x v = Cons (subst e1 x v) (subst e2 x v)
subst (Head e) x v = Head (subst e x v)
subst (Tail e) x v = Tail (subst e x v)
subst (IsEmpty e) x v = IsEmpty (subst e x v)

subst e _ _ = e

-- diz se a expressão ja terminou de ser calculada (é um valor)
-- precisamos disso por causa das listas: 1 + 1 : [] ainda não terminou,
-- só vira valor depois que o 1 + 1 vira 2
isValue :: Expr -> Bool
isValue (Num _) = True
isValue (Boolean _) = True
isValue (Lam _ _ _) = True
isValue (EmptyList _) = True
isValue (Cons e1 e2) = isValue e1 && isValue e2
isValue _ = False

eval :: Expr -> Int 
eval (Num n) = n 
eval (Sum e1 e2) = 
    let v1 = eval e1 
        v2 = eval e2 
      in v1 + v2 
eval (Mult e1 e2) = 
    let v1 = eval e1 
        v2 = eval e2 
      in v1 * v2 

step :: Expr -> Expr 
step (Sum (Num n1) (Num n2)) = Num (n1 + n2)
step (Sum (Num n1) e2) = 
    let e2' = step e2 
     in Sum (Num n1) e2' 
step (Sum e1 e2) = 
    let e1' = step e1 
     in Sum e1' e2 
step (Mult (Num n1) (Num n2)) = Num (n1 * n2)
step (Mult (Num n1) e2) = 
    let e2' = step e2 
     in Mult (Num n1) e2' 
step (Mult e1 e2) = 
    let e1' = step e1 
     in Mult e1' e2 
step (App (Lam x t body) arg) = subst body x arg
step (App e1 e2) = App (step e1) e2

-- == fizemos igual a soma: primeiro o lado esquerdo, depois o direito e no fim compara
step (Equal (Num n1) (Num n2)) = Boolean (n1 == n2)
step (Equal (Num n1) e2) =
    let e2' = step e2
     in Equal (Num n1) e2'
step (Equal e1 e2) =
    let e1' = step e1
     in Equal e1' e2

-- if: vai calculando a condição até virar true ou false, ai escolhe o then ou o else
step (If (Boolean True) e2 _) = e2
step (If (Boolean False) _ e3) = e3
step (If e1 e2 e3) = If (step e1) e2 e3

-- let x = e1 in e2: troca o x pelo e1 dentro do e2
-- é a mesma ideia de fazer (\x -> e2) e1, por isso usa o subst igual no App
step (Let x e1 e2) = subst e2 x e1

-- LISTAS
-- no ':' calcula primeiro o elemento da frente e depois o resto da lista
step (Cons e1 e2)
  | not (isValue e1) = Cons (step e1) e2
  | otherwise        = Cons e1 (step e2)

-- head de lista vazia não tem o que devolver, então da erro
-- (o type checker não pega isso porque o tipo não diz se a lista ta vazia)
step (Head (EmptyList _)) = error "Erro: head de lista vazia"
-- se a lista ja ta toda calculada devolve o primeiro, se não calcula mais um passo dela
step (Head (Cons e1 e2))
  | isValue (Cons e1 e2) = e1
step (Head e) = Head (step e)

-- tail é igual o head, mas devolve o resto da lista (o e2)
step (Tail (EmptyList _)) = error "Erro: tail de lista vazia"
step (Tail (Cons e1 e2))
  | isValue (Cons e1 e2) = e2
step (Tail e) = Tail (step e)

-- isEmpty: lista vazia da True, lista com elemento da False
step (IsEmpty (EmptyList _)) = Boolean True
step (IsEmpty (Cons e1 e2))
  | isValue (Cons e1 e2) = Boolean False
step (IsEmpty e) = IsEmpty (step e)

step e = e

execute :: Expr -> [Expr]
execute e | step e == e = [e] 
          | otherwise   = e : execute (step e) 