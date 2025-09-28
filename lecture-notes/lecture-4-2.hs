-- Functor is some container type that can be mapped
class Functor f where
    map :: (a -> b) -> f a -> f b

instance Functor [] where
    map :: (a -> b) -> [a] -> [b]
    map f [] = []
    map f (x: xs) = f x : map f xs

instance Functor Box where
    map :: (a -> b) -> Box a -> Box b
    map f (B x) = B (f x)

-- Comparing to Mappable class in lecture-4
-- fmap (+1) (Just 5)   -- works, because Maybe is a Functor
-- map' (+1) (Just 5)   -- won’t work, unless you also define `Mappable Maybe`

fmap (+1) [1,2,3,4] -- [2,3,4,5]
fmap (+2) (Just 2) -- Just 3
fmap (+1) Nothing -- Nothing


-- Given
head' :: [a] -> Maybe a
head' [] = Nothing
head' (x: _) = Just x

ls = [1,2,3]
x = head' ls
y = case x of 
    Just z -> Just $ z + 1
    Nothing -> Nothing

-- instead of the above, fmap would be easier
x = head' ls
y = fmap (+1) x


