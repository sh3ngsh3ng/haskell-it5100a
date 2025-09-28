

-- If constructor has just one argument can use newtype instead of data
newtype State s a = State (s -> (a, s))

runState :: State s a -> (s -> (a, s))
runState (State s) = s

instance Functor (State s) where
    fmap :: (a -> b) -> State s a -> State s b
    fmap f (State s) = State (\st -> 
            let (a, st') = s st
            in (f a , st')
        )

instance Applicative (State s) where
    pure :: a -> State s a
    pure x = State (x,)
    (<*>) :: State s (a -> b) -> State s a -> State s b
    State f <*> State x = State $ \s ->
        let (f', s') = f s
            (x', s'') = x s'
        in (f' x', s'')

instance Monad (State s) where
    return :: a -> State s a
    return = pure
    (>>=) :: State s a -> (a -> State s b) -> State s b
    State a >>= f = State $ \s ->
        let (a', s') = a s
            r = f a'
        in runState r s'


put :: s -> State s ()
put x = State (const ((), x))

get :: State s s
get = State (\s -> (s, s))


-- 1. Filter out all odd numbers in a list
-- 2. Keep track of how many numbers have been filtered
filterOdd :: [Int] -> [Int]
filterOdd [] = []
filterOdd (x: xs) =
    | odd x = filterOdd xs
    | otherwise = x : filterOdd xs


filterOddM :: [Int] -> State Int [Int]
filterOddM [] = return []
filterOddM (x: xs) =
    | odd x = do
        num <- get 
        let new_num = num + 1
        num <- put
        filterOddM xs
    | otherwise = do
        res <- filterOdd xs
        return (x : res)


type Memo = [(Int, Int)]
fib :: Int -> State [(Int, Int)] Int
fib 0 = return 0
fib 1 = return 1
fib n = do
    memo <- get
    case lookup n memo of
        Just res -> return res
        Nothing -> do
            r1 <- fib (n - 1)
            r2 <- fib (n - 2)
            let result = r1 + r2
            memo' <- get
            let new_memo = (n, result) : memo'
            return (r1 + r2)

 


main :: IO()
main = do
    let res = fib 40
    let x = runState res []
    print (fst x)