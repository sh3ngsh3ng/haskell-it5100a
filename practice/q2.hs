

priceCalculator :: IO()
priceCalculator = do
    orderType <- getLine

    if orderType == "meal"
        then do
            burgerStr <- getLine
            drinkStr <- getLine

            let result = readMeal burgerStr drinkStr
            case result of
                Left err -> putStrLn err
                Right meal -> do
                    print meal
                    putStrLn $ show (priceOfMeal meal)
    else do
        burgerStr <- getLine

        let result = readAlaCarte burgerStr
        case result of
            Left err -> putStrLn err
            Right alaCarte -> do
                print alaCarte
                putStrLn $ show (priceOfAlaCarte alaCarte)