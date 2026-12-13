module Lexer where

import Data.Char (isDigit, isSpace, isAlpha, isAlphaNum)

type Id = String

data Token = TokNum Int
           | TokSum
           | TokMult
           | TokOpenPar
           | TokClosePar
           -- tokens que faltavam do que a gente viu em aula
           | TokTrue   -- true
           | TokFalse  -- false
           | TokEq     -- == (comparação)
           | TokIf     -- if
           | TokThen   -- then
           | TokElse   -- else
           | TokLam    -- a barra \ que começa o lambda
           | TokArrow  -- -> (aparece no lambda e nos tipos de função)
           | TokLet    -- let
           | TokAssign -- = (só um, do let)
           | TokIn     -- in
           -- tokens das listas
           | TokOpenBrack  -- [
           | TokCloseBrack -- ]
           | TokColon      -- : (coloca um elemento na frente da lista)
           | TokTypeColon  -- :: (pra dizer o tipo da lista vazia)
           | TokHead    -- head, pega o primeiro elemento
           | TokTail    -- tail, pega a lista sem o primeiro
           | TokIsEmpty -- isEmpty, diz se a lista ta vazia
           | TokTyInt   -- o nome do tipo Int, ex: [] :: [Int]
           | TokTyBool  -- o nome do tipo Bool, ex: [] :: [Bool]
           | TokId Id   -- nome de variável (guarda o nome)
           deriving (Show, Eq)

data Expr = Num Int
          | Boolean Bool
          | Sum Expr Expr
          | Mult Expr Expr
          | Equal Expr Expr
          | If Expr Expr Expr
          | Var Id
          | Lam Id Ty Expr
          | App Expr Expr
          | Let Id Expr Expr -- let x = e1 in e2 (nome, valor e o corpo)
          -- listas
          | EmptyList Ty   -- lista vazia, guarda o tipo dos elementos (no [] :: [Int] guarda TInt)
          | Cons Expr Expr -- o ':', primeiro o elemento e depois o resto da lista
          | Head Expr
          | Tail Expr
          | IsEmpty Expr   -- da true ou false
          deriving (Show, Eq)

data Ty = TInt
        | TBool
        | TFun Ty Ty
        | TList Ty -- tipo das listas, ex: [Int] fica TList TInt
        deriving (Show, Eq)

lexer :: String -> [Token]
lexer [] = []
lexer ('+':cs) = TokSum : lexer cs
lexer ('*':cs) = TokMult : lexer cs
lexer ('(':cs) = TokOpenPar : lexer cs
lexer (')':cs) = TokClosePar : lexer cs

-- o == tem que vir antes do =, se não ele lê == como dois = separados
lexer ('=':'=':cs) = TokEq : lexer cs
lexer ('=':cs) = TokAssign : lexer cs

-- no haskell a barra precisa ser escrita '\\', mas é só um \
lexer ('\\':cs) = TokLam : lexer cs
lexer ('-':'>':cs) = TokArrow : lexer cs

-- listas
lexer('[':cs) = TokOpenBrack : lexer cs
lexer(']':cs) = TokCloseBrack : lexer cs
-- mesma coisa do ==: o :: tem que ser testado antes do :
lexer (':':':':cs) = TokTypeColon : lexer cs
lexer (':':cs) = TokColon : lexer cs

lexer (c:cs) | isSpace c = lexer cs
             | isDigit c = lexNum (c:cs)
             -- se começa com letra ou _ é uma palavra (variável ou palavra reservada)
             | isAlpha c || c == '_' = lexIdent (c:cs)
             | otherwise = error ("Erro lexico: caracter invalido '" ++ [c] ++ "'")

-- junta todos os dígitos seguidos num número só e continua lendo o resto
lexNum :: String -> [Token]
lexNum cs = case span isDigit cs of
              (numStr, rest) -> TokNum (read numStr) : lexer rest

-- o que pode ter no nome de uma variável: letra, número, _ e ' (que nem no haskell, ex: x')
isIdChar :: Char -> Bool
isIdChar c = isAlphaNum c || c == '_' || c == '\''

-- lê a palavra inteira e vê se é uma palavra reservada
-- se não for nenhuma delas é nome de variável (TokId)
lexIdent :: String -> [Token]
lexIdent cs = case span isIdChar cs of
                -- da aula
                ("true", rest)  -> TokTrue : lexer rest
                ("false", rest) -> TokFalse : lexer rest
                ("if", rest)    -> TokIf : lexer rest
                ("then", rest)  -> TokThen : lexer rest
                ("else", rest)  -> TokElse : lexer rest
                ("let", rest)   -> TokLet : lexer rest
                ("in", rest)    -> TokIn : lexer rest

                -- das listas
                ("head", rest) -> TokHead : lexer rest
                ("tail", rest) -> TokTail : lexer rest
                ("isEmpty", rest) -> TokIsEmpty : lexer rest
                ("Int", rest)  -> TokTyInt : lexer rest
                ("Bool", rest) -> TokTyBool : lexer rest
                (ident, rest)  -> TokId ident : lexer rest
