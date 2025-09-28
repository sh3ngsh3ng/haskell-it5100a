-- Composing

safeDiv :: Int -> Int -> Maybe Int
safeDiv x 0 = Nothing
safeDiv x y = Just (x `div` y)


safeDiv 5 10 :: Maybe Int
(`safeDiv` 2) :: Int -> Maybe Int

-- if we were to do 5 divide 10 divide 2
-- fmap (`safeDiv` 2) (safeDiv 5 10) :: Maybe (Maybe Int)
-- This will result in nested Maybe(s)
-- Thus, we use a flatmap in this scenario
-- flatmap (`safeDiv` 2) (safeDiv 5 10) :: (Maybe Int)
-- >>= (`safeDiv` 2) (safeDiv 5 10) :: (Maybe Int)
-- Data structures that allow us to do this are called monads

-- ((10 `div` 5) `div` 2) `div` 3
-- (10 `safeDiv` 5) >>= (`safeDiv` 2) >>= (`safeDiv` 3)

-- IF 
-- x :: Maybe a
-- f :: a -> Maybe b
-- fmap f x gives Maybe (Maybe a)
-- do x >>= f which gives Maybe a


-- (10 `safeDiv` 5) >>= (\x -> (Just (x + 1)))
-- => Just 3
-- (10 `safeDiv` 5) >>= (\x -> (Just (x + 1))) >>= (\y -> Just (y - 1))
-- => Just 2


-- fmap (\x -> [x, x + 1]) [1, 3]
-- => [[1,2], [3, 4]]

-- [1, 3] >>= (\x -> [x, x + 1])
-- => [1, 2, 3, 4]


cartesian_product :: [a] -> [b] -> [(a, b)]
cartesian_product xs xy = xs >>= (\x -> ys >>= (\y -> return (x, y)))
-- cartesian_product [1,2] [3]
-- => [(1, 3), (2, 3)]

-- A nicer way to write it
cartesian_product' :: [a] -> [b] -> [(a, b)]
catesian_product' xs ys
    = do x <- xs
         y <- ys
         return (x, y)


-- An alternative to the below with do notation:
-- (10 `safeDiv` 5) >>= (`safeDiv` 2) >>= (`safeDiv` 3)

do
    x <- 10 `safeDiv` 5
    y <- x `safeDiv` 2
    z <- y `safeDiv` 3
    return z

do x <- [1,2,3]
   y <- [4, 5]
   return (x + y)
-- => [5, 6, 6, 7, 7, 8]