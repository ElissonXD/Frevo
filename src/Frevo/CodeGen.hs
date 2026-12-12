module Frevo.CodeGen (generatePython) where

import Data.List (intercalate)
import Frevo.AST

generatePython :: [Stmt] -> String
generatePython stmts =
  unlines
    [ pythonRuntime
    , ""
    , genBlock 0 stmts
    ]

-- Tradução de expressões
genExpr :: Expr -> String
genExpr (EInt n) = show n
genExpr (EFloat x) = show x
genExpr (EStr s) = show s 
genExpr (EBool True) = "True"
genExpr (EBool False) = "False"
genExpr (EVar name) = safeIdent name
genExpr (EList elems) = "[" ++ intercalate ", " (map genExpr elems) ++ "]"
genExpr (ENeg e) = "(-" ++ genExpr e ++ ")"
genExpr (ENot e) = "(not " ++ genExpr e ++ ")"
genExpr (EBinOp Div l r) = "_frevo_div(" ++ genExpr l ++ ", " ++ genExpr r ++ ")"
genExpr (EBinOp op l r) = "(" ++ genExpr l ++ " " ++ genOp op ++ " " ++ genExpr r ++ ")"
genExpr (ECall name args) = genCall name args


-- Tradução de Operadores
genOp :: Op -> String
genOp Add = "+"
genOp Sub = "-"
genOp Mul = "*"
genOp Div = "/" 
genOp Eq  = "=="
genOp Le  = "<="
genOp Ge  = ">="
genOp Lt  = "<"
genOp Gt  = ">"
genOp And = "and"
genOp Or  = "or"
genOp Mod = "%"


--Auxiliares de indentação
ind :: Int -> String
ind n = replicate (n * 4) ' '

safeIdent :: String -> String
safeIdent s = "_f_" ++ s


--Geradores de comandos
genBlock :: Int -> [Stmt] -> String
genBlock n [] = ind n ++ "pass"
genBlock n stmts = intercalate "\n" (map (genStmt n) stmts)

genStmt :: Int -> Stmt -> String
genStmt n (SAt _ stmt) = genStmt n stmt
genStmt n (SDecl _ name expr) =
  ind n ++ safeIdent name ++ " = " ++ genExpr expr
genStmt n (SAssign name expr) =
  ind n ++ safeIdent name ++ " = " ++ genExpr expr
genStmt n (SCall name args) =
  ind n ++ genCall name args
genStmt n (SIf cond thenB elseB) =
  let header = ind n ++ "if " ++ genExpr cond ++ ":\n" ++ genBlock (n + 1) thenB
      elsePart = case elseB of
        Nothing -> ""
        Just stmts -> "\n" ++ ind n ++ "else:\n" ++ genBlock (n + 1) stmts
   in header ++ elsePart
genStmt n (SWhile cond body) =
  ind n ++ "while " ++ genExpr cond ++ ":\n" ++ genBlock (n + 1) body
genStmt n (SFor var iterExpr body) =
  ind n ++ "for " ++ safeIdent var ++ " in " ++ genExpr iterExpr ++ ":\n" ++ genBlock (n + 1) body
genStmt n (SReturn expr) =
  ind n ++ "return " ++ genExpr expr
genStmt n SBreak =
  ind n ++ "break"
genStmt n SContinue =
  ind n ++ "continue"
genStmt n (SFun name params _ body) =
  let paramList = intercalate ", " (map (safeIdent . snd) params)
      header = ind n ++ "def " ++ safeIdent name ++ "(" ++ paramList ++ "):\n"
   in header ++ genBlock (n + 1) body
genStmt n (SImportMod _) = ind n ++ "pass"
genStmt n (SImportFile _) = ind n ++ "pass"

-- Traduz função como argumento de alta ordem
genFuncRef :: Expr -> String
genFuncRef (EVar "maiuscula") = "str.upper"
genFuncRef (EVar "minuscula") = "str.lower"
genFuncRef (EVar "raiz")      = "math.sqrt"
genFuncRef (EVar "arredonda") = "round"
genFuncRef (EVar "chao")      = "math.floor"
genFuncRef (EVar "teto")      = "math.ceil"
genFuncRef (EVar "absoluto")  = "math.fabs"
genFuncRef (EVar "quantoTem") = "len"
genFuncRef expr               = genExpr expr

-- Geradores de funções do Frevo
genCall :: String -> [Expr] -> String
-- Módulo built-in
genCall "quantoTem" [arg] = "len(" ++ genExpr arg ++ ")"
genCall "encanga" [a, b]  = "(" ++ genExpr a ++ " + " ++ genExpr b ++ ")"
genCall "espia" [arg]     = "_frevo_espia(" ++ genExpr arg ++ ")"
genCall "pergunta" [arg]  = "_frevo_pergunta(" ++ genExpr arg ++ ")"
genCall "bota" [lista, elemExpr] =
  "(" ++ genExpr lista ++ " + [" ++ genExpr elemExpr ++ "])"
genCall "tira" [lista] =
  "(" ++ genExpr lista ++ "[:-1])"
genCall "tira" [lista, idx] =
  "([x for i, x in enumerate(" ++ genExpr lista ++ ") if i != " ++ genExpr idx ++ "])"
genCall "pega" [lista, idx] =
  "(" ++ genExpr lista ++ ")[" ++ genExpr idx ++ "]"
genCall "aplica" [lista, fn] =
  "list(map(" ++ genFuncRef fn ++ ", " ++ genExpr lista ++ "))"
genCall "enxuga" [lista, initVal, fn] =
  "functools.reduce(" ++ genFuncRef fn ++ ", " ++ genExpr lista ++ ", " ++ genExpr initVal ++ ")"
-- Módulo matemática
genCall "raiz" [arg]         = "math.sqrt(" ++ genExpr arg ++ ")"
genCall "potencia" [a, b]    = "math.pow(" ++ genExpr a ++ ", " ++ genExpr b ++ ")"
genCall "arredonda" [arg]    = "round(" ++ genExpr arg ++ ")"
genCall "chao" [arg]         = "math.floor(" ++ genExpr arg ++ ")"
genCall "teto" [arg]         = "math.ceil(" ++ genExpr arg ++ ")"
genCall "absoluto" [arg]     = "math.fabs(" ++ genExpr arg ++ ")"
-- Módulo texto
genCall "maiuscula" [arg]    = "(" ++ genExpr arg ++ ").upper()"
genCall "minuscula" [arg]    = "(" ++ genExpr arg ++ ").lower()"
genCall "parte" [a, b]       = "(" ++ genExpr a ++ ").split(" ++ genExpr b ++ ")"
genCall "troca" [a, b, c]    = "(" ++ genExpr a ++ ").replace(" ++ genExpr b ++ ", " ++ genExpr c ++ ")"
genCall "temTexto" [a, b]    = "(" ++ genExpr b ++ " in " ++ genExpr a ++ ")"
-- Funções definidas pelo usuário
genCall name args =
  safeIdent name ++ "(" ++ intercalate ", " (map genExpr args) ++ ")"
-- temporario
pythonRuntime :: String
pythonRuntime = unlines
  [ "import functools"
  , "import sys"
  , "import math"
  , ""
  , "def _frevo_render(v):"
  , "    if v is None:"
  , "        return 'Nadica'"
  , "    if isinstance(v, bool):"
  , "        return 'Certo' if v else 'Errado'"
  , "    if isinstance(v, list):"
  , "        items = ['\"' + x + '\"' if isinstance(x, str) else _frevo_render(x) for x in v]"
  , "        return '[' + ', '.join(items) + ']'"
  , "    return str(v)"
  , ""
  , "def _frevo_espia(v):"
  , "    print(_frevo_render(v))"
  , ""
  , "def _frevo_pergunta(prompt):"
  , "    sys.stdout.write(prompt)"
  , "    sys.stdout.flush()"
  , "    line = sys.stdin.readline()"
  , "    if line == '':"
  , "        raise EOFError('pergunta ficou sem resposta: a entrada acabou')"
  , "    return line.rstrip('\\r\\n')"
  , ""
  , "def _frevo_div(a, b):"
  , "    if b == 0:"
  , "        raise ZeroDivisionError('divisão por zero')"
  , "    return a // b if isinstance(a, int) and isinstance(b, int) else a / b"
  , ""
  , "def _frevo_mod(a, b):"
  , "    if b == 0:"
  , "        raise ZeroDivisionError('módulo por zero')"
  , "    return a % b"
  ]