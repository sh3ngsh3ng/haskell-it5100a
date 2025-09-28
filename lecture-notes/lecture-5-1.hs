-- Railway Pattern

-- In Haskell, Maybe is a type constructor
-- data Maybe a = Nothing | Just a 
-- Maybe a means "a value of type a, or nothing at all"
-- it is a sum type (also called a tagged union, algebraic data type)
-- Maybe is the type, Nothing and Just are constructors


-- data Maybe a = Just a | Nothing

head' :: [Int] -> Maybe Int
head' (x: xs) = Just x
head' [] = Nothing

head_str :: [Char] -> Maybe Char
head_str (x: xs) = Just x
head_str [] = Nothing

-- Making function polymorphic
head2 :: [a] -> Maybe a
head2 (x: xs) = Just x
head2 [] = Nothing


headTimesTwo :: [Int] -> Int
headTimesTwo ls = 
    let x = head ls -- throws an error when empty list
    in x * 2

handleTimesTwo' :: [Int] -> Maybe Int
handleTimesTwo' ls =
    let x :: Maybe Int = head' ls
    -- in case x of 
    --     Just y -> Just (y * 2)
    --     Nothing -> Nothing
    in fmap (*2) x


-- data Either a b = Left a | Right b
-- Convention is that Left is the error

head'' :: [a] -> Either String a
head'' (x: xs) = Right x
head'' [] = Left "The list is empty"


-- Functor
-- Definition: Something that can be mapped
-- class Functor (f :: * -> *) where
--     fmap :: (a -> b) -> f a -> f b

-- fmap (+1) [1,2,3,4] -- [2,3,4,5]
-- fmap (+1) (Just 2) -- Just 3
-- fmap (+1) (Right 2) -- Right 3
-- fmap (+1) "abc" -- Type error -> (+1) cannot work on characters

data Box a = B a
    deriving (Show, Eq)

instance Functor Box where
    fmap :: (a -> b) -> Box a -> Box b
    fmap f (B x) = B (f x)

-- fmap (+1) (B 3) -- B 4



safeDiv :: Int -> Int -> Int
safeDiv x y = x `div` y

safeDiv' :: Int -> Int -> Either String Int
safeDiv' x 0 = Left "can't divide by zero"
safeDiv' x y = Right (x `div` y)

myFunction :: Int -> Int
myFunction x =
    let y = 10 `div` x
    in y + 5

myFunction' :: Int -> Either String Int
myFunction' x =
    let y = 10 `safeDiv'` x
    in fmap (+5) y