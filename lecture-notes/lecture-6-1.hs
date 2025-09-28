
-- >>
-- [1, 2] >>= (\x -> [(x, 3)])
-- => [(1, 3), (2, 3)]

-- [1, 2] >>= (\_ -> [3])
-- => [3, 3]

-- [1, 2] >> [3]
-- => [3, 3]


-- do Notation
-- Monadic Bind vs Pure Bind

-- Function that:
-- 1. Divide 100 by 5
-- 2. Divide that result by 3
-- 3. add 2 to the result
-- 4. return it

safeDiv :: Int -> Int -> Maybe Int
safeDiv x 0 = Nothing
safeDiv x y = Just (x `div` y)

g :: Int
g =
    let x = 100 `div` 5
        y = x `div` 3
        z = y + 2
    in z

t :: Maybe Int
t = do 
    x <- 100 `safeDiv` 5
    y <- x `safeDiv` 3
    let z = y + 2
    return z

-- map (+2) [1, 2, 3]
-- => [3, 4, 5]

-- map (Just . (+2)) [1,2,3]
-- => [Just 3, Just 4, Just 5]

-- mapM (Just . (+2)) [1, 2, 3]
-- => Just [3, 4, 5]


import Text.Read
:{
    toInt :: String -> Int
    toInt = read
:}
toInt "123"
-- => 123
toInt "123 fawef"
-- => Error

:{
    listStrToListInt :: [String] -> [Int]
    listStrToListInt ls = map toInt ls
:}
listStrToListInt ["1", "2", "3"]
-- => [1, 2, 3]

import Text.Read (readMaybe)
:{
    toIntM :: String -> Maybe Int
    toIntM :: readMaybe
:}

toIntM "123"
-- => Just 123
toIntM "123 gewagf"
-- => Nothing

:{
    listStrToListIntM :: [String] -> Maybe [Int]
    listStrToListIntM ls = mapM toIntM ls
:}

listStrToListIntM ["1", "2", "3"]
-- => Just [1, 2, 3]
listStrToListIntM ["1", "2", "lifhj 23"]
-- => Nothing