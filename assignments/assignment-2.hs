module JSONOps where

import JSON
import TransformOn

-- TODO: Question 1
instance TransformOn JSON JSON where
    transformOn :: (JSON -> JSON) -> JSON -> JSON
    transformOn f (O kvs) = f (O [(k, transformOn f v) | (k, v) <- kvs])
    transformOn f (L xs)  = f (L (map (transformOn f) xs))
    transformOn f x       = f x

addAll :: (TransformOn JSON a) => Int -> a -> a
addAll k = transformOn f
  where
    f (N x) = N (x + k)
    f x     = x

negateAll :: (TransformOn JSON a) => a -> a
negateAll = transformOn f
    where
        f (B x) = B (not x)
        f x = x

filterNull :: (TransformOn JSON a) => a -> a
filterNull = transformOn f
    where
        f (O kvs) = O [(k, v) | (k, v) <- kvs, v /= Null]
        f (L xs) = L [x | x <- xs, x /= Null]
        f x = x


getN :: JSON -> Maybe Int
getN (N x) = Just x
getN _ = Nothing

queryKey :: String -> JSON -> Maybe JSON
queryKey k (O kvs) = lookup k kvs
queryKey _ _ = Nothing

getScore :: String -> JSON -> Maybe Int
getScore courseCode student = do
    courses <- queryKey "courses" student
    selectedCourse <- queryKey courseCode courses
    score <- queryKey "score" selectedCourse
    getN score
