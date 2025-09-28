-- Monadic Controls


------- WHEN -------
-- For haskell, if must comes with else. Use when in situations where
-- else is not needed
f :: Int -> IO Int
f x = do
    when (x > 10)
        (print x)
    return x

main :: IO()
main = 
    _ <- f 10
    _ <- f 11
    return ()

------- Gaurds -------
factorialM :: Int -> Maybe Int
factorialM n = do
    guard(n >= 0) -- Negative check
    if n == 0
        then return 1
        else do r <- factorial (n-1) -- monad binding
                return (n * r) -- return monad
-- factorial 0 = 1
-- factorial n = n * factorial (n - 1)

import Control.Monad
ls = [-2, -1, 0, 1, 2]
:{
    ls2 = do x <- ls
            guard (x > 0)
            return x
:}

ls2
-- => [1, 2]
ls3 = [x * 2 | x <- ls, x > 0]
-- => [2, 4]