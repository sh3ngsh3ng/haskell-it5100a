-- A Functor is a TYPECLASS
-- A typeclass can be thought of as an interface


data Tree a = Tip a | Branch (Tree a) (Tree a) deriving Show
instance Functor Tree where
    fmap func (Tip a) = Tip (func a)
    fmap func (Branch left right) = Branch (fmap func left) (fmap func right)
-- We are saying that this specific class (Tree) is a functor, and this is how fmap works

-- x = Branch (Tip 4) (Branch (Tip 5) (Tip 6))
-- fmap (+3) x -- Branch (Tip 7) (Branch (Tip 8) (Tip 9))


instance Applicative Tree where
    pure = Tip
    Tip f <*> t = fmap f t
    Branch left right <*> t = Branch (left <*> t) (right <*> t)

-- x = Branch (Tip 4) (Branch (Tip 5) (Tip 6))
-- Tip (*4) <*> x 
-- => Branch (Tip 16) (Branch (Tip 20) (Tip 24))
-- Branch (Tip (+1)) (Tip (*2)) <*> x
-- => Branch (Branch (Tip 5) (Branch (Tip 6) (Tip 7))) (Branch (Tip 8) (Branch (Tip 10) (Tip 12)))
