module Clojure.DeSugar where

import Language.Haskell.Exts.Syntax as HS



--deSugar (Listcomp exp (q:qs)) =


--rule (a) page 132

-- an element the pattern doesn't match is skipped, not an error

deSugar (HS.ListComp l exp ((QualStmt _ (Generator _ gpat gexp)):qs))
    = (App l
       (Var l (UnQual l (Ident l "flat-map")))
       (Tuple l Boxed [ok gpat, gexp])
      )
    where rest = deSugar (ListComp l exp qs)
          ok (PVar _ _) = Lambda l [gpat] rest
          ok _ = LCase l [Alt l gpat (UnGuardedRhs l rest) Nothing,
                          Alt l (PWildCard l) (UnGuardedRhs l (List l [])) Nothing]

--rule (b)
deSugar (ListComp l exp ((QualStmt _ (Qualifier _ guard)): qs)) = 
    If l (deSugar guard)
           (deSugar (ListComp l exp qs))
           (List l [])
          

--rule (c) 
--deSugar (ListComp exp []) = (App (App (Var (Special Cons)) exp) (List []))
deSugar (ListComp l exp []) = (InfixApp l exp (QConOp l (Special l (Cons l))) (List l []))

deSugar (ListComp _ _ _) = error "only generators and guards are supported in a list comprehension"



                                                          
--deSugar 


                                                                        

deSugar x = x
                                                                        
                                                                                                                                        
                                                                
                                                                
                                                                
                                                                    




    

