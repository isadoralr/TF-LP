module Main where 

import Lexer
import Parser
import TypeChecker
import Interpreter

-- trocamos o eval pelo execute porque o eval só devolve Int e não da pra mostrar lista nem true/false
-- o last pega o ultimo passo do execute, que é o resultado final
main = getContents >>= print . last . execute . typecheck . parser . lexer
