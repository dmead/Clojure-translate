module Clojure.DeSugar where

import Language.Haskell.Exts.Syntax as HS



--deSugar (Listcomp exp (q:qs)) =


--rule (a) page 132

deSugar (HS.ListComp l exp ((QualStmt _ (Generator _ gpat gexp)):qs)) 
    = (App l
       (Var l (UnQual l (Ident l "flatmap")))
       (Tuple l Boxed [(Lambda l [gpat]
                           (deSugar (ListComp l exp qs))), gexp])
      )

--rule (b)
deSugar (ListComp l exp ((QualStmt _ (Qualifier _ guard)): qs)) = 
    If l (deSugar guard)
           (deSugar (ListComp l exp qs))
           (List l [])
          

--rule (c) 
--deSugar (ListComp exp []) = (App (App (Var (Special Cons)) exp) (List []))
deSugar (ListComp l exp []) = (InfixApp l exp (QConOp l (Special l (Cons l))) (List l []))



                                                          
--deSugar 


                                                                        

deSugar x = x
                                                                        
                                                                                                                                        
                                                                
                                                                
                                                                
                                                                    




    

