import Control.Monad.State.Lazy
import Syntax

type Env = [(Name, Value)]

data Value = Abs (Value -> Value)
           | Neut Neut

data Neut = Sym Name
          | Cons Neut Term -- cons neutral and term

eval :: Term -> Env -> Value
eval (Var x)     env = find env x
eval (Lam x t)   env = Abs (\v -> eval t ((x, v) : env))
eval (App t1 t2) env = apply (eval t1 env) (eval t2 env)

apply :: Value -> Value -> Value
apply v1 v2 = case v1 of
    Abs  f -> f v2
    Neut n -> Neut (Cons n (evalState (readback v2) 0)) -- readback the argument after evaluation

find :: Env -> Name -> Value
find ((x', v) : env) x = if x' == x then v else find env x

readback :: Value -> State Int Term
readback (Abs f) = do
    x <- freshVar
    t <- readback (f (Neut (Sym x)))
    return $ Lam x t
readback (Neut (Sym x)) = return $ Var x
readback (Neut (Cons n t2)) = do
    t1 <- readback (Neut n)
    return $ App t1 t2

normalize :: Term -> Term
normalize t = evalState (readback (eval t [])) 0

main :: IO ()
main = do
    let k = Lam "x" (Lam "y" (Var "x"))
    let s = Lam "x" (Lam "y" (Lam "z" (App (App (Var "x") (Var "z")) (App (Var "y") (Var "z")))))
    let skk = App (App s k) k
    print $ normalize skk
    let zero = Lam "f" (Lam "x" (Var "x"))
    let succ = Lam "n" (Lam "f" (Lam "x" (App (Var "f") (App (App (Var "n") (Var "f")) (Var "x")))))
    print $ normalize (App succ zero)
    print $ normalize (App succ (App succ zero))
