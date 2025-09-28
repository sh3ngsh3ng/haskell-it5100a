-- Match
match :: [Int] -> Int -> [(Int, Int)]
match ls target = do
    i <- ls
    j <- ls
    if i + j == target
        then return (i, j)
        else []


-- Type Classes
class HasArea a where
    area :: a -> Double

-- Data Type
-- sum type with 3 constructors
data Shape = Circle Double 
            | Rectangle Double Double
            | Triangle Double Double

data House = H [Room]

data Room = R { roomName :: String, shape :: Shape }

-- Type-specific implementations
instance HasArea Shape where
    area (Circle r) = pi * r ^ 2
    area (Rectangle w h) = w * h
    area (Triangle w h) = w * h / 2

instance HasArea Room where
    area x = area $ shape x

instance HasArea House where
    -- pattern matching
    area (H rooms) = sum $ map area rooms


-- Function that uses new area function
totalArea :: [Shape] -> Double
totalArea [] = 0
totalArea (x : xs) = area x + totalArea xs
-- Point free style:
-- totalArea = sum . map area

-- totalArea :: [Room] -> Double
-- totalArea = sum . map area

-- Adding constraints to make it polymorphic
-- totalArea :: forall a. HasArea a => [a] -> Double
-- totalArea = sum . map area

xs :: [Shape] = [Rectangle 1 2, Triangle 3 4]
ys :: [House] = [H [R "bedroom" (Rectangle 1 2)]]


data Student = Undergraduate String Int
            | Graduate String Int String
            deriving (Show, Eq)

-- instance Show Student where
--     show (Undergraduate n i) = "Undergraduate " ++ n ++ " " ++ show i
--     show (Graduate n i u) = "Graduate " ++ n ++ " " ++ show i 

-- instance Eq Student where
--     (Undergraduate n i) == (Undergraduate n' i') = n == n' && i == i'
--     (Graduate n i) == (Graduate n' i') = n == n' && i == i'

studentId :: Student -> Int
studentId (Undergraduate _ id) = id
studentId (Graduate _ id) = id

instance Eq Student where
    -- (==) :: Student -> Student -> Bool
    -- Function definition without specifying type
    -- Because alrdy specified Student, so Haskell infers
    x == y = studentId x == studentId y


-- Putting typed signature for functions
-- Local/ Auxillary functions no need
reverseStudentName :: Student -> Student
reverseStudentName (Undergraduate name id) =
        Undergraduate n' id
    where n' = reverse name


-- Infix form
(+) 1 2

-- Use instance so that we can have two functions that looks very different to have the same name

eqStudent :: Student -> Student -> Bool
eqStudent (Undergraduate name1 age1) (Undergraduate name2 age2) = name1 == name2 && age1 == age2
eqStudent (Graduate name1 age1 thesis1) (Graduate name2 age2 thesis2) = name1 == name2 && age1 == age2 && thesis1 == thesis2


lookup' :: [Student] -> Student -> Bool
lookup' [] _ = False
lookup' (x: xs) student = 
    if eqStudent x student
        then True
        else lookup' xs student

lookupInt :: [Int] -> Int -> Bool
lookupInt [] _ = False
lookupInt (x:xs) n = if eqInt x n then True else lookupInt xs n


-- Both functiuon above are the same but the comparison eqStudent and eqInt is different
-- An improvement on this 
generalLookup :: [a] -> a -> (a -> a -> Bool) -> Bool
generalLookup [] _ f = False -- base case
generalLookup (x: xs) n f =
    if f x n 
        then True 
        else generalLookup xs n

-- A further improvement
generalLookup' :: Eq a => [a] -> a -> Bool
generalLookup' [] _ = False
generalLookup' (x: xs) n =
    if x == n then True else generalLookup' xs n


-- Map, Filter, Reduce

-- Mapping
mapList :: (Int -> Int) -> [Int] -> [Int]
mapList f [] = []
mapList f (x: xs) = f x : mapList f xs

-- Making it polymorphic
mapList' :: (a -> b) -> [a] -> [b]
mapList' f [] = []
mapList' f (x: xs) = f x : mapList' f xs


data Box a = B a
x :: Box Int
x = B 3
y :: Box String
y = B "Hello"

mapBox :: (Int -> Int) -> Box Int -> Box Int
mapBox f (B x) = B (f x)

-- Making it polymorphic
mapBox' :: (a -> b) -> Box a -> Box b
mapBox' f (B x) = B (f x)

-- Comparing mapList' and mapBox'\
-- mapList' :: (a -> b) -> [a] -> [b]
-- mapList' f [] = []
-- mapList' f (x: xs) = f x : mapList' f xs
---
-- mapBox' :: (a -> b) -> Box a -> Box b
-- mapBox' f (B x) = B (f x)

-- Essentially doing the same thing, applying functions to elements
-- Can use type class

-- f is a type level function
-- if we change f to [] or Box, it is essentially the bottom two instances
class Mappable f where
    map' :: (a -> b) -> f a -> f b

instance Mappable [] where
    map' :: (a -> b) -> [a] -> [b]
    map' f [] = []
    map' f (x: xs) = f x : map' f xs

instance Mappable Box where
    map' :: (a -> b) -> Box a -> Box b
    map' f (B x) = B (f x)

-- This function is defined using the Mappable constraint.
-- It doesn't care if 'f' is a List, a Box, or anything else—it only
-- relies on the fact that map' is defined for 'f'.
addOneToMappable :: (Mappable f, Num a) => f a -> f a
addOneToMappable container = map' (+ 1) container


