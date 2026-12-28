{- |
The 'CodeGen' module provides the transformer from a clojure AST into executeable code

class instances for Generateable of clojure ASTS are provided

-}

module Clojure.CodeGen where

import Data.Char
import Data.List
import Numeric (showHex)


import Clojure.Syntax



{- | The 'Generateable' class is used for types representing clojure ASTS 
 which we want to traxnsform into executable code

Every dependant type of a clojure AST is generateable

-}


class Generateable a where 
    gen  :: a -> String

instance Generateable Namespace where
   gen a = genNamespace a
    
instance Generateable Sexp where
    gen x = gensexp x 0



gparen x = "(" ++ x ++ ")"
gbrackets x = "[" ++ x ++ "]"
backquote x = "`" ++ x
backtick x = "'" ++ x
gnil = "()"
space = "  "
--space = ++ . " ".  ++

{- | 
   'genNamespace' converts the AST of a clojure namespace to executeable code

   for now, namespace constructs are ommited for simplicity

-}

genNamespace :: Namespace -> String
genNamespace (Namespace name []) = ""
genNamespace (Namespace name functions) =
    -- Haskell functions may use ones defined further down
    "(declare " ++ unwords [gen f | Func f _ <- functions] ++ ")\n\n" ++
    concat (map (\x -> (gensexp x 0)) functions)



{- | 'gensexp' converts the AST of an S-expression into executable code
   

   Each special form for clojure needs it's own forms, so we'll generate the code accordingly

-}

fromPattern (Pat x) = x


gensexp :: Sexp -> Int -> String
gensexp Nil spaces = (indent spaces) ++ gnil
gensexp WildCard spaces = "_"
gensexp Cons spaces= "cons "
gensexp (Atomic x) spaces = gen x
gensexp (Func name clauses) spaces = genfunction name clauses
gensexp (List []) spaces = gnil
gensexp (List x) spaces = 
    gparen $ "list " ++ (foldr (\y -> (((gen y)++ " ") ++)) [] x)
gensexp (Plist []) spaces = gnil
gensexp (Plist x) spaces = 
    gparen $ (foldr (\y -> (((gen y)++ " ") ++)) [] x)
gensexp (Apply x y) spaces =  gparen $ (gen x) ++ " " ++ (genParam y)
gensexp (InfixApply x op z) spaces = 
    gparen $ ((gensexp op spaces) ++ " " ++ 
             (genParam x) ++ " " ++ (genParam z)) 
gensexp (PInfixApply x op z) spaces = 
    gparen $ ((gensexp op spaces) ++ space ++
             (gen x)  ++ space ++ 
             (gen z))
gensexp (Lambda pats body) spaces = genclauses "fn" "lambda" [BMatch (Plist pats, body)]
gensexp (Cases clauses) spaces = genclauses "fn" "lambda" clauses
gensexp (IF x y z) spaces = gparen $ unwords ["if", gen x, gen y, gen z]
gensexp (Gensym x) y = "(gensym " ++ gen x ++ ")"
gensexp x _ = error ("can't gen this:  " ++ (show x))
 
              
genatoms :: [String] -> [Char]
genatoms (x:xs) = gparen $  (foldr (\q -> ((q ++ " ") ++)) [] (x:xs))
genvector x = gbrackets $ genatoms x
genLet vec body  =  gparen $ "let "  ++ (genvector vec) ++ body


genParam (List []) = gnil
genParam (Plist []) = gnil
genParam (Plist x) = 
    gparen $  (foldr (\y -> (((gen y)++ " ") ++)) [] x)
genParam (List x) = 
    gparen $ "list " ++ (foldr (\y -> (((genParam y)++ " ") ++)) [] x)
genParam x = gen x


genStmt (Gen e1 e2) = "(" ++ (gen e1) ++ " <- " ++ (gen e2) ++ ")"
genStmt (Qualifier e) = gen e

{- | 'genclauses' generates a curried function from its clauses.

   Every argument is collected before any clause is tried, because the clauses
   of a Haskell function are matched against all of its arguments:

   > mymap f []     = []
   > mymap f (x:xs) = f x : mymap f xs

   becomes

   > (defn mymap [arg-1] (fn [arg-2] (match-case mymap (list arg-1 arg-2)
   >     (f ()) ()
   >     (f (cons x xs)) (cons (f x) ((mymap f) xs)))))

   A single clause made only of variables needs no matching, and they become
   the parameters. Generated names have a dash, which a Haskell name can't.

-}

genclauses :: String -> String -> [Sexp] -> String
genclauses header name clauses =
    case clauses of
      [BMatch (Plist pats, body)] | all simple pats -> curried (map gen pats) (gen body)
      _ -> curried args (gparen $ "match-case " ++ name ++ " " ++ matched ++ concat (map genclause clauses))
    where
      arity = case clauses of
                (BMatch (Plist pats, _)):_ -> length pats
                _ -> error ("can't gen clauses:  " ++ show clauses)
      args = ["arg-" ++ show n | n <- [1 .. arity]]
      matched = if arity == 1 then head args else gparen (unwords ("list" : args))

      curried (p:ps) body =
          gparen $ header ++ " [" ++ p ++ "] " ++ foldr (\q b -> "(fn [" ++ q ++ "] " ++ b ++ ")") body ps
      curried [] _ = error (name ++ " has no arguments")

      genclause (BMatch (Plist [pat], body)) = "\n    " ++ gen pat ++ " " ++ gen body
      genclause (BMatch (pats, body)) = "\n    " ++ gen pats ++ " " ++ gen body
      genclause x = error ("can't gen clause:  " ++ show x)

      simple (Atomic (Ident _)) = True
      simple WildCard = True
      simple _ = False


{- | 'genfunction' does the code generation for a function definition form -}

genfunction :: Sexp -> [Sexp] -> String
genfunction name clauses = genclauses ("defn " ++ gen name) (gen name) clauses ++ "\n\n"

instance Generateable Atom where
    gen x = genatom x


--instance Generateaboe Pattern where
 --   gen x
{- | 'genatom' generates the the code for  non list items in an s-expression


as in the list

> ((1 2 3) 1 2.0 4 fifty nil)

the atomic parts are 1,2,3 1, 2.0, 4 and fifty


-}


genatom :: Atom -> String
genatom (Lit x) = genchar x
genatom (Int x) = (show x)
genatom (String x) = x
genatom (Ident x) = genident x
genatom (Var x) = x
genatom (Symbol x) = x


{- | 
   'indent' indents a line some spaces 

-}

indent x = replicate x ' '


{- | 'genident' keeps Haskell names that mean something to Clojure, or that the
   generated code itself uses, from being taken for the real thing: @list@
   becomes @list_@
-}

genident :: String -> String
genident x | x `elem` reserved = x ++ "_"
           | otherwise = x
    where reserved = ["cons", "declare", "defn", "fn", "list",
                      "catch", "def", "false", "finally", "new", "nil", "quote",
                      "recur", "throw", "true", "try", "var"]


{- | 'genchar' writes a character the way Clojure does -}

genchar :: Char -> String
genchar x = '\\' : case x of
    ' '  -> "space"
    '\n' -> "newline"
    '\t' -> "tab"
    '\r' -> "return"
    _ | isAscii x && isPrint x -> [x]
      | otherwise -> 'u' : replicate (4 - length hex) '0' ++ hex
    where hex = showHex (ord x) ""
