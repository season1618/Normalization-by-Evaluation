module Syntax where

import Control.Monad.State.Lazy

type Name = String

data Term = Var Name
          | Lam Name Term
          | App Term Term

data Type = Base
          | Arrow Type Type

instance Show Term where
    show (Var x) = x
    show (Lam x t) = "λ" ++ x ++ ". " ++ show t
    show (App t1 t2) = "(" ++ show t1 ++ " " ++ show t2 ++ ")"

freshVar :: State Int Name
freshVar = do
    id <- get
    put $ id + 1
    return $ "x" ++ show id
