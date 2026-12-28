{- |
The 'Translate' module implements a transformational grammer 
that converts an AST for haskell into one for clojure

This module uses the haskell-src-ext AST to represent haskell.
It transforms those types into the clojure representation 
found in Clojure.Sytnax

-}


module Clojure.Translate where

import Language.Haskell.Exts.Syntax as HS hiding (Namespace)
import Clojure.Syntax as Sexp
import Clojure.DeSugar as DS
import Clojure.AstTransform

class Translateable a where
    translate :: a -> Namespace


instance Translateable (Module l) where
    translate a = translateModule a


--bind (Gen e1 e2) rhs  = Let (Binds [(e1, e2)]) (bind rhs)
--bind (Qualifier exp) rhs = Do exp exp
--bind (LetStmt (Binds [(e1,e2)])) = 



{- | 'translateModule' translates a haskell module into a clojure namespace.
   a module usually contains information about imports/exports and compiler directives
as well as a list of declarations. For now, we're just preseving the name along with declarations.
-}

-- a file without a module header is module Main
modstring (Just (ModuleHead _ (ModuleName _ x) _ _)) = x
modstring Nothing = "Main"

translateModule :: Module l -> Namespace
translateModule (Module _  modhead _ _ decl) = 
    Namespace (modstring modhead) ( map (translateDecl) decl)


{- | 'translateDecl' translates a declaration found under a haskell module to a clojure
S-expression. this could be almost anything listed in the haskell spec, but is just function 
bindings for now.
-}


matchname (Match _  name _  _ _ ) =  name



translateDecl :: Decl l -> Sexp
translateDecl (FunBind _ matches) = 
    let funcname = translateName . matchname . head $ matches        
    in Func funcname (map (translateMatch False ) matches)
--    in unpackLambdas $ Func funcname (map (translateMatch False ) matches)

{-
translateDecl (PatBind srcloc pat (Maybe atype) rhs binds) =
    let funcname = translateName . matchname . head $ matches
    in 
-}

{- | 
   'translateQName' translates qualified names into a list atom 
-}

translateQName :: QName l -> Sexp
translateQName (UnQual _ x) = translateName x
translateQName (Special _ x) =  translateSpecial x
 

translateSpecial :: SpecialCon l -> Sexp
translateSpecial (HS.Cons _) = Sexp.Cons


{- | 
   'translateQOP' translates qualified and unqualified operators into S-expressions
-}



--translate bindings declarations, as opposed to top level ones which have different syntax
translateBDecl  (PatBind _ pat (UnGuardedRhs _ exp) binds)  = (translatePattern pat, translateExp exp)


translateBinds (BDecls _ decls) = Sexp.Binds $ map translateBDecl decls


--translateStmt :: HS.Stmt -> Sexp.Stmt
translateStmt (HS.Generator _ pat exp) = Sexp.Gen (translatePattern pat) (translateExp exp)
translateStmt (HS.Qualifier _ exp) = Sexp.Qualifier (translateExp exp)
translateStmt (HS.LetStmt _ binds) = Sexp.LetStmt (translateBinds binds)

translateQualStmt (QualStmt _ stmt) = translateStmt stmt

translateQOP :: QOp l -> Sexp
translateQOP (QVarOp _ x) = translateQName x
translateQOP (QConOp _ x) = translateQName x


{- |
   'translateExp' translates haskell expressions into equivilent S-expressions
-}

translateExp :: Exp l -> Sexp
translateExp (Con _ x ) = translateQName x
translateExp (HS.Var _ x ) = translateQName x
translateExp (HS.Lit _ x) = translateLiteral x
translateExp (HS.InfixApp _ a sym b) = InfixApply (translateExp a) (translateQOP sym) (translateExp b)
translateExp (App _ x y) = Apply (translateExp x) (translateExp y)
--translateExp (HS.List []) = Sexp.Nilc
translateExp (HS.List _ x) = Sexp.List (map translateExp x)
translateExp (HS.Tuple _ _ x) = Sexp.List (map translateExp x)
translateExp (Paren _ x) = translateExp x
translateExp (HS.If _ x y z ) = Sexp.IF (translateExp x) (translateExp  y) (translateExp z)
translateExp (HS.Lambda loc pats exp) = 
    if (length pats == 1) then
    Sexp.Lambda (map (translatePattern) pats) (translateExp exp)
    else 
    Sexp.Lambda [translatePattern (head pats)] (translateExp (HS.Lambda loc (tail pats) exp))

translateExp (HS.ListComp l exp stmts) = translateExp $ DS.deSugar  $ (HS.ListComp l exp stmts)




{- | 'translateMatch' translates a match section of a function declaration
  into a clojure function definition
 -}

--translateMatch :: Match -> Sexp
--translateMatch curried (Match _  name (p1:[])  _    (UnGuardedRhs rhs) binds)  =
 --           (BMatch (translatePattern p1, translateExp rhs))

translateMatch curried (Match _  name (p1:[])  (UnGuardedRhs _ rhs) binds)  =
    if (curried == True) 
    then Sexp.Lambda [translatePattern p1]
             (BMatch (translatePattern p1, translateExp rhs))
    else (BMatch (translatePattern p1, translateExp rhs))

translateMatch curried (Match l  name (p1:pats)  (UnGuardedRhs l' rhs) binds) 
  =   if (curried == True)
      then Sexp.Lambda [translatePattern p1] 
               (BMatch (translatePattern p1, 
            (translateMatch True (Match l name  (pats) (UnGuardedRhs l' rhs) binds))))
      else           
          (BMatch 
           (translatePattern p1,     
                (translateMatch True (Match l name  (pats) (UnGuardedRhs l' rhs) binds))))
           


                  

{- | 'translateLiteral' converts a haskell literal into an s-expression atom

-}
--translateLiteral::  Literal -> Atom
translateLiteral (HS.Char _ x _) = Atomic (Sexp.Lit x)
translateLiteral (HS.Int _ x _) = Atomic (Sexp.Int x)

--translateName :: Name -> Atom
translateName (HS.Ident _ x) = Atomic $ Sexp.Ident x
translateName (HS.Symbol _ x) = Atomic $ Sexp.Symbol x




translatePattern (PVar _ x) = translateName x
translatePattern (PInfixApp _ e1 op e2) = PInfixApply (translatePattern e1) (translateQName op) (translatePattern e2)
translatePattern (PParen _ x) = translatePattern x
--translatePattern (PList []) = Nil
translatePattern (PList _ x) = Sexp.Plist (map (translatePattern) x)
translatePattern (HS.PTuple _ _ x) = Sexp.Plist (map translatePattern x)
translatePattern (HS.PWildCard _) = WildCard
translatePattern (PLit _ _ x) = translateLiteral x
