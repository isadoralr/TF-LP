module TypeChecker where 

import Lexer

type Ctx = [(Id, Ty)]

lookupType :: Id -> Ctx -> Either String Ty 
lookupType x ctx = case lookup x ctx of 
  Just t -> Right t 
  Nothing -> Left $ "Variável não declarada " ++ x 

inferType :: Ctx -> Expr -> Either String Ty 
inferType _ (Num _) = Right TInt 
inferType _ (Boolean _) = Right TBool 
inferType ctx (Var x) = lookupType x ctx 
inferType ctx (Lam x tArg body) = do
  let ctx' = (x, tArg) : ctx 
  tBody <- inferType ctx' body 
  return (TFun tArg tBody)
inferType ctx (App e1 e2) = do 
    tFun <- inferType ctx e1 
    tArg <- inferType ctx e2 
    case tFun of 
      (TFun tIn tOut) -> 
        if tIn == tArg 
          then Right tOut 
          else Left $ "Tipo de argumento incorreto. Esperado: " 
                      ++ show tIn ++ " Recebido: " ++ show tArg 
      _ -> Left "Erro: Tentativa de aplicar algo que não é função."  
inferType ctx (Sum e1 e2) = do 
    t1 <- inferType ctx e1 
    t2 <- inferType ctx e2 
    if t1 == TInt && t2 == TInt 
      then Right TInt 
      else Left "Erro: Soma exige dois inteiros"

-- igual a soma, so muda a mensagem (tava faltando no codigo da aula)
inferType ctx (Mult e1 e2) = do
    t1 <- inferType ctx e1
    t2 <- inferType ctx e2
    if t1 == TInt && t2 == TInt
      then Right TInt
      else Left "Erro: Multiplicação exige dois inteiros"

inferType ctx (Equal e1 e2) = do
    t1 <- inferType ctx e1
    t2 <- inferType ctx e2 
    if t1 == TInt && t2 == TInt 
      then Right TBool 
      else Left "Erro: Comparação exige dois inteiros"

inferType ctx (If e1 e2 e3) = do 
    tCond <- inferType ctx e1 
    tThen <- inferType ctx e2 
    tElse <- inferType ctx e3 
    if tCond /= TBool 
      then Left "Erro: a condição do 'if' deve ser Booleana"
      else if tThen /= tElse 
             then Left "Erro: Ramos do 'if' devem ter o mesmo tipo"
             else Right tThen

-- let x = e1 in e2
-- primeiro descobre o tipo do e1, depois coloca o x com esse tipo no contexto
-- e verifica o e2 (parecido com o que o Lam faz com o parametro)
inferType ctx (Let x e1 e2) = do
    t1 <- inferType ctx e1
    let ctx' = (x, t1) : ctx
    inferType ctx' e2

-- LISTAS
-- a lista vazia ja vem com o tipo escrito, então é só devolver ele
-- ex: [] :: [Int] tem tipo TList TInt
inferType _ (EmptyList t) = Right (TList t)

-- e1 : e2
-- o e2 tem que ser uma lista, e o e1 tem que ser do mesmo tipo que os elementos dela
-- ex: 1 : [] :: [Bool] da erro porque 1 é Int e a lista é de Bool
inferType ctx (Cons e1 e2) = do
    t1 <- inferType ctx e1
    t2 <- inferType ctx e2
    case t2 of
      (TList tElem) ->
        if t1 == tElem
          then Right (TList tElem)
          else Left $ "Erro: elemento de tipo diferente da lista. Esperado: "
                      ++ show tElem ++ " Recebido: " ++ show t1
      _ -> Left "Erro: o lado direito de ':' deve ser uma lista"

-- head: se recebe uma lista de Int devolve um Int (o tipo do elemento)
inferType ctx (Head e) = do
    t <- inferType ctx e
    case t of
      (TList tElem) -> Right tElem
      _ -> Left "Erro: 'head' só pode ser aplicado a uma lista"

-- tail: devolve o resto da lista, então o tipo continua sendo o da lista
inferType ctx (Tail e) = do
    t <- inferType ctx e
    case t of
      (TList tElem) -> Right (TList tElem)
      _ -> Left "Erro: 'tail' só pode ser aplicado a uma lista"

-- isEmpty: aceita lista de qualquer tipo (por isso o _) e sempre devolve Bool
inferType ctx (IsEmpty e) = do
    t <- inferType ctx e
    case t of
      (TList _) -> Right TBool
      _ -> Left "Erro: 'isEmpty' só pode ser aplicado a uma lista"

typecheck :: Expr -> Expr 
typecheck e = case inferType [] e of 
                Right _  -> e 
                Left err -> error ("Type error: " ++ err)
