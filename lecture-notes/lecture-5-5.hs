-- Monad, just like a functor and an applicative is a typeclass
-- Monad applies a function (regular function (+3) (*2)) to a wrapped value and returns a wrapped value

half x = if even x
    then Just (x `di` 2)
    else Nothing
-- (Just 4) >>= half
-- => Just 2


-- Just 4 >>=
-- (Just 4) >>= half
-- half 4

-- Nothing >>= half
-- => Nothing

-- class Monad a where
--     -- bind
--     (>>=) :: m a -> (a -> m b) -> m b
--     -- "m" = monad
--     -- m a = (Just2 4)
--     -- (Just2 4) is a monad
--     -- (a -> m b) = half 

data Maybe2 a = Just2 a | Nothing2 deriving Show

instance Functor Maybe2 where
    fmap func (Just2 val) = Just2 (func val)
    fmap func Nothing2 = Nothing2

instance Applicative Maybe2 where
    pure = Just2
    Just2 f <*> j = fmap f j
    Nothing2 <*> j = Nothing2

-- (>>=) :: m a -> (a -> m b) -> m b
instance Monad Maybe2 where
    Nothing2 >>= f = Nothing2
    Just2 val >>= f = f val




data Tree a = Tip a | Branch (Tree a) (Tree a) deriving Show
instance Functor Tree where
    fmap func (Tip a) = Tip (func a)
    fmap func (Branch left right) = Branch (fmap func left) (fmap func right)

instance Applicative Tree where
    pure = Tip
    Tip f <*> t = fmap f t
    Branch left right <*> t = Branch (left <*> t) (right <*> t)

g x | x == 4 = (Tip 99) | otherwise = Branch (Tip (x * 2)) (Tip (x*4))

instance Monad Tree where
    Tip a >>= f = f a
    Branch left right >>= f = Branch (left >>= f) (right >>= f)


-- x = Branch (Tip 4) (Branch (Tip 5) (Tip 6))
-- x >>= g
-- => Branch (Tip 99) (Branch (Branch (Tip 10) (Tip 20) (Branch (Tip 12) (Tip 24)))

