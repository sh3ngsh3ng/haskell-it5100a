

cumulativeSum :: Num a => [a] -> [a]
cumulativeSum [] = []
cumulativeSum (x:xs) = tail (scanl (+) 0 (x:xs))


cumulativeAvg :: Fractional a => [a] -> [a]
cumulativeAvg [] = []
cumulativeAvg xs = zipWith (/) (cumulativeSum xs) (map fromIntegral [1 ..])

data Ingredient = B -- Bun
                | C
                | P
                | V
                | O
                | M
    deriving (Show, Eq, Read)

type Burger = [Ingredient]

data DrinkType = Coke | Sprite | Pepsi deriving (Show, Eq, Read)



readIngredient :: Char -> Either String Ingredient
readIngredient s = case c of 
    'B' -> Right B
     _  -> Left (ingredientErrorMessage c)


readBurger :: String -> Either String Burger
readBurger [] = return []
readBurger xs = traverse readIngredient xs


readAlaCarte :: String -> Either String AlaCarte
readAlaCarte burgerStr =
    case readBurger burgerStr of
        Left err -> Left err
        Right b  -> Right (AlaCarte b)

readMeal :: String -> String -> Either String Meal
readMeal burgerStr drinkStr = do
    -- 1. Read the burger string. If it fails (Left), the whole do-block stops and returns the Left.
    burger <- readBurger burgerStr
    -- 2. Read the drink string. If it fails, the do-block stops and returns the Left.
    drink <- readDrink drinkStr
    -- 3. If both succeed, implicitly return the successful result (Right (Meal burger drink)).
    pure (Meal burger drink)