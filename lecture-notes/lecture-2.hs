let x = 1 + 2 in x + 3

(let x = 1 + 2 in x + 3) * 2


if 1 == 2 then 3 else 4
if 1 == 2 then 3 else if 1 == 3 then 5 else 6

:{
    if 1 == 2 then
        3
    else if 1 == 5 then
        4
    else 
        5
:}

fac n = if n == 0 then
            1
        else
            n * fac (n - 1)

fac n = 
    if n == 0 then
        1
    else
        n * fac (n - 1)

-- Guard
fac' n
    | n == 0 = 1
    | otherwise = n * fac' (n - 1)


x = let y  = 1 in y + 3
x' = y + 3
    where y = 1

x = [1, 2, 3]
x !! 1 -- indexing like x[1]

y = [1, 3..7] -- list(range(1, 8, 2))
-- [1,3,5,7]

z = [1..10] -- list(range(1, 11))

['a'..'e']
-- "abcde"


-- List comprehension
x = [1,2,3]
y = "abc"
[(i, j) | i <- x, j <- y, odd i]
-- [(1, 'a'), (1, 'b'), (1, 'c'), (3, 'a'), (3, 'b'), (3, 'c')]
-- python equivalent
-- [(i, j) for i in x for j in y if i %  2 == 1]


[]
0 : [] -- [0]
0 : (1 : []) -- [0,1]
0 : 1 : 2 : [] -- [0,1,2]

:{
f :: Int -> Int -> Int -- Function that receives two int
add x y = x + y
:}

:t add -- Int -> Int -> Int

f :: Int -> Int -> [Int]
f x n =
    if n == 0 then
        []
    else
        let r = f x (n - 1)
        in x : r

((*4) . (+2)) 3 -- 20