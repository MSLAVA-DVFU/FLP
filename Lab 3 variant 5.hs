type Set = [Int]

-- Создание множества из списка
makeSet :: [Int] -> Set
makeSet [] = []
makeSet (x:xs)
    | x `elem` xs = makeSet xs
    | otherwise = x : makeSet xs

--Проверка включения множества в другое
subSet :: Set -> Set -> Bool
subSet a b = all (`elem` b) a

--Проверка равенства двух множеств
equal :: Set -> Set -> Bool
equal a b = subSet a b && subSet b a

--Подсчет числа элементов множества
cardinality :: Set -> Int
cardinality [] = 0
cardinality (x:xs) = 1 + cardinality xs

--Вывод на экран элементов множества
printSet :: Set -> IO ()
printSet [] = putStrLn ""
printSet [x] = putStrLn (show x)
printSet (x:xs) = do
    putStr ( show x ++ " ")
    printSet xs

--Поиск минимального элемента множества
minEl :: Set -> Maybe Int
minEl [] = Nothing
minEl (x:xs) =
    case minEl xs of
        Just m -> Just (min x m)
        Nothing -> Just x

--Поиск максимального элемента множества
maxEl :: Set -> Maybe Int
maxEl [] = Nothing
maxEl (x:xs) =
    case maxEl xs of
        Just m -> Just (max x m)
        Nothing -> Just x

--отношение эквивалентности двух элементов множества p(x,y)
mod3 :: Int -> Int -> Bool
mod3 x y = x `mod` 3 == y `mod` 3

--Разбиение множества на классы эквивалентности
partition :: (Int -> Int -> Bool) -> Set -> [Set]
partition p [] = []
partition p (x:sx) = (x : eq) : partition p (filter (`notElem` eq) sx)
    where
        eq = filter (p x) sx

main:: IO ()
main = do
    let a = makeSet [1, 2, 2, 3, 4, 17, 33, 23, 8, 9, 0]
    let b = makeSet [2, 3, 4]

    printSet (b)
    print(subSet a b)
    print(equal a b)
    print(cardinality a)
    print(maxEl b)
    print(minEl b)
    print(partition mod3 b)
    print (mod 2 3)
    print (mod 4 3)