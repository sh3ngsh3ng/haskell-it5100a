head' :: [a] -> Maybe a
head' (x: xs) = Just x
head' [] = Nothing

-- Consider the following
anotherFunction :: Int
anotherFunction =
    let x = head' [1,2,3]
        y = head' [4, 5, 6]
      in fmap (+) x y

-- This causes an issue because how do we add Maybe(s)?

-- This is wehre Applicative Functors comes in
-- Applicative Functors are extensions of Functors. I.e. every Applicative is a functor
-- Has two methods
class Functor f => Applicative f where
    pure :: a -> f a -- puts into a wrapper
    (<*>) :: f (a -> b) -> f a -> f b

-- pure 1 :: Maybe Int -- Just 1
-- pure 1 :: Either String Int -- Right 1

-- x :: Int
-- f :: Int -> String
-- f x :: String

-- x' :: Maybe Int
-- f' :: Maybe (Int -> String)
-- f' <*> x' :: Maybe String
-- <*> application operator


anotherFunction' :: Maybe Int
anotherFunction' =
    let x :: Maybe Int = head' [1,2,3]
        y :: Maybe Int = head' [4, 5, 6]
    in (fmap (+) x) <*> y
-- anotherFunction -- Just 5


-- FOR fmap
-- x :: Maybe a
-- f :: a -> b
-- DO fmap f x

-- 
-- x :: Maybe a
-- y :: Maybe b
-- f :: a -> b -> c
-- fmap f x <*> y -- or can be written as f <$> x <*> y | pure f <*> x <*> y

--
-- (<$>) = fmap

-- 
data User = U Int String
myUser :: Maybe User
myUser = 
    let x :: Maybe Int = Just 1
        y :: Maybe String = Just "John"
      in U <$> x <*> y

-- import Control.Applicative
-- (+) <$> (Just 1) <*> (Just 2) -- Just 3
-- (+) <$> (Right 1) <*> (Left "something went wrong!") -- Left "somehitng went wrong"


