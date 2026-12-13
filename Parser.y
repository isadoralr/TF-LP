{
module Parser where
import Lexer
}

%name parser
%tokentype { Token }
%error { parseError }

%token
    num     { TokNum $$ }
    '+'     { TokSum }
    '*'     { TokMult }
    '('     { TokOpenPar }
    ')'     { TokClosePar }

    -- da aula
    true    { TokTrue }
    false   { TokFalse }
    '=='    { TokEq }
    if      { TokIf }
    then    { TokThen }
    else    { TokElse }
    '\\'    { TokLam }
    '->'    { TokArrow }
    let     { TokLet }
    '='     { TokAssign }
    in      { TokIn }
    var     { TokId $$ }

    -- das listas
    '['     { TokOpenBrack }
    ']'     { TokCloseBrack }
    ':'     { TokColon }
    '::'    { TokTypeColon }
    head    { TokHead }
    tail    { TokTail }
    isEmpty { TokIsEmpty }
    Int     { TokTyInt }
    Bool    { TokTyBool }

-- precedencia: mais embaixo tem mais prioridade
--
-- '->', else e in ficam com a menor de todas, assim o corpo do lambda, do if e do let
-- pega tudo que vem depois. ex: \x : Int -> x + 1 é um lambda que devolve x + 1
--
-- o == é %left, então 1 == 2 == 3 vira (1 == 2) == 3 e o type checker da erro
-- (tentamos %nonassoc mas o happy dava um erro estranho de "panic" em vez de erro sintatico)
--
-- o ':' é %right porque a lista monta da direita pra esquerda:
-- 1 : 2 : [] tem que ser 1 : (2 : [])
%right '->' else in
%left '=='
%right ':'
%left '+'
%left '*'

%%

-- a gramatica ficou dividida em 3 niveis: Exp, App e Atom
-- precisou porque na aplicação de função (f x) não tem nenhum simbolo entre o f e o x,
-- e com tudo no Exp o happy ficava cheio de conflito

-- Exp: o nivel mais "fraco", com lambda, if, let e os operadores
Exp : '\\' var ':' Type '->' Exp    { Lam $2 $4 $6 }
    | if Exp then Exp else Exp      { If $2 $4 $6 }
    | let var '=' Exp in Exp        { Let $2 $4 $6 }
    | Exp '+' Exp                   { Sum $1 $3 }
    | Exp '*' Exp                   { Mult $1 $3 }
    | Exp '==' Exp                  { Equal $1 $3 }
    | Exp ':' Exp                   { Cons $1 $3 }
    | App                           { $1 }

-- App: aplicação de função e as funções de lista
-- "App Atom" deixa aplicar varios argumentos: f x y fica (f x) y
-- o head/tail/isEmpty ficam aqui pra pegar só o que vem logo depois,
-- então head l + 1 é (head l) + 1 e não head (l + 1)
App : App Atom                      { App $1 $2 }
    | head Atom                     { Head $2 }
    | tail Atom                     { Tail $2 }
    | isEmpty Atom                  { IsEmpty $2 }
    | Atom                          { $1 }

-- Atom: as coisas mais simples, que não precisam de parenteses em volta
-- (e qualquer expressão entre parenteses também vira um Atom)
Atom : num                          { Num $1 }
     | true                         { Boolean True }
     | false                        { Boolean False }
     | var                          { Var $1 }
     | '(' Exp ')'                  { $2 }
     | '[' ']' '::' '[' Type ']'    { EmptyList $5 }

-- tipos, usados no parametro do lambda e no [] :: [Tipo]
-- [Type] chama ele mesmo, por isso da pra fazer lista de lista: [[Int]]
-- o tipo de função tem que ir entre parenteses, se não confunde com a seta do lambda
-- ex: \f : (Int -> Int) -> f 1
Type : Int                          { TInt }
     | Bool                         { TBool }
     | '[' Type ']'                 { TList $2 }
     | '(' Type '->' Type ')'       { TFun $2 $4 }

{
parseError :: [Token] -> a
parseError _ = error "Erro sintatico!"
}
