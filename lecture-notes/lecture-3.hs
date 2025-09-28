
reverse [1,2,3,4]

data Clinic a where
    Vet :: Clinic Animal
    Hospital :: Clinic Person

data Expr a = IntLiberal Int
            | Addition (Expr Int) (Expr Int)
            | BoolLiteral BoolLiteral
            | IfThenElse (Expr Bool) (Expr a) (Expr a)


data Expr a where
    IntLiteral :: Int -> Expr Int
    Addition :: (Expr Int) -> (Expr Int) -> Expr Int
    BoolLiteral :: Bool -> Expr Bool
    IfThenElse :: (Expr Bool) -> (Expr a) -> (Expr a) -> Expr a



:{
class MyTypeClass a where
    f :: a -> String
:}

:{
instance MyTypeClass A where
    f :: A -> String
    f _ = "hello"
}:

f A -- "hello"