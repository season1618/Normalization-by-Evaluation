import Control.Monad.State.Lazy
import Syntax

type Env = [(Name, Value)]

data Value = Abs (Value -> Value)
           | Syn Term

eval :: Term -> Env -> Value
eval (Var x)     env = find env x
eval (Lam x t)   env = Abs (\v -> eval t ((x, v) : env))
eval (App t1 t2) env = apply (eval t1 env) (eval t2 env)

apply :: Value -> Value -> Value
apply v1 v2 = case v1 of
    Abs f -> f v2

find :: Env -> Name -> Value
find ((x', v) : env) x = if x' == x then v else find env x

reflect :: Type -> Term -> Value
reflect Base        t = Syn t
reflect (Arrow a b) t = Abs (\v -> reflect b (App t (evalState (reify a v) 0)))

reify :: Type -> Value -> State Int Term
reify Base        (Syn t) = return t
reify (Arrow a b) (Abs f) = do
    x <- freshVar
    t <- reify b (f (reflect a (Var x)))
    return $ Lam x t

normalize :: Type -> Term -> Term
normalize a t = evalState (reify a (eval t [])) 0

main :: IO ()
main = do
    let t1 = Arrow Base Base
        t2 = Arrow t1 t1
        t3 = Arrow t2 t2
    let k = Lam "x" (Lam "y" (Var "x"))
    let s = Lam "x" (Lam "y" (Lam "z" (App (App (Var "x") (Var "z")) (App (Var "y") (Var "z")))))
    let skk = App (App s k) k
    print $ normalize t1 skk
    print $ normalize t2 skk
    -- eta-equality
    print $ normalize t3 (Lam "x" (Var "x"))
    print $ normalize t3 (Lam "f" (Lam "x" (App (Var "f") (Var "x"))))
    print $ normalize t3 (Lam "g" (Lam "f" (Lam "x" (App (App (Var "g") (Var "f")) (Var "x")))))
