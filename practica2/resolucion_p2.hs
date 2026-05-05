-- para compilar:
--      ghc pruebas.hs
-- requiere de una funcion main

-- para Interpretar:
--      ghci pruebas.hs

-- los comandos del Intérprete llevan como prefijo ':', e.g. ":quit" para salir


--ej1

{-
    --prueba
    func :: Int -> Int
    func x = 2 * x

    --a
    test :: (Num a, Eq a) => (a -> a) -> a -> Bool
    test f x = f x == x + 2

    --b
    esMenor :: Ord a => a -> a -> Bool
    esMenor y z = y < z

    --c
    eq :: Eq a => a -> a -> Bool
    eq a b = a == b

    --d
    showVal :: Show a => a -> String
    showVal x = "Valor: " ++ show x
-}

-- ej2

{-
    :t (+5)             Int -> Int
    :t (0<)             (Num a, Ord a) => a -> Bool
    :t ('a':)           [Char] -> [Char]
    :t (++"\n")         [Char] -> [Char]
    :t filter (==7)     (Num a, Eq a) => [a] -> [a]
    :t map (++[1])      Num a => [[a]] -> [[a]]
-}

-- ej3

{-
    --a
    f3a :: (Int -> Int) -> Int
    f3a f = f 1

    --b
    f3b :: Int -> (Int -> Int)
    f3b x y = x + y

    --c
    f3c :: (Int -> Int) -> (Int -> Int)
    f3c f x = f (f x)
    --d
    f3d :: Int -> Bool
    f3d x   | mod x 2 == 0  = True 
            | otherwise     = False

    --e
    f3e :: Bool -> (Bool -> Bool)
    f3e True    False   = True
    f3e False   True    = True
    f3e _       _       = False

    --f
    f3f :: (Int, Char) -> Bool
    f3f (x, c) = [c] == show x

    --g
    f3g :: (Int, Int) -> Int
    f3g (x, y) = x * x + y * y

    --h
    f3h :: Int -> (Int, Int)
    f3h x = (x, (- x))

    --i
    f3i :: a -> Bool
    f3i x = True

    --j
    f3j :: a -> a
    f3j x = x
-}

--4

{-

    -- a. Está bien formulada
    e4a :: Bool
    e4a = if true then false else true where false = True ; true = False

    -- b. Está mal formulada
    -- c.
    e4c :: Bool
    e4c = False == (5 >= 4)
    -- d. Está mal formulada
    -- e
    e4d :: Int
    e4d = 1 + if('a' < 'z') then - 1 else 0
    -- f. Está mal formulada
    -- g.
    e4g :: Bool
    e4g = if fst p then fst p else snd p where p = (True, False)



    --5
    -- a.
    f1 :: a -> a
    --f1 x = let (y, z) = (x, x) in y
    f1 x = x
    -- b
    greater :: Ord a => (a, a) -> Bool
    -- greater (x, y) = if(x > y) then True else False
    greater (x, y) = x > y
    -- c
    f2 :: Num a => (a, a) -> a
    -- f2 (x, y) = let z = x + y in g (z, y) where g (a, b) = a - b
    f2 (x, y) = x

    --6
    -- a.
    smallest :: Ord a => (a, a, a) -> a
    smallest = \(x, y, z) -> let f = \a -> \b -> if a < b then a else b in f x (f y z)
    -- b.
    second :: a -> a -> a
    second = \x -> \y -> y
    -- c.
    andThen :: Bool -> Bool -> Bool
    andThen = \x -> \y -> if x then y else False
    -- d.
    twice :: (a -> a) -> a -> a
    twice = \f -> \a -> f (f a)
    -- e.
    flip_ :: (a -> a -> a) -> a -> a -> a
    flip_ = \f -> \x -> \y -> f y x
    -- f.
    inc_ :: Num a => a -> a
    inc_ = \x -> x + 1

    --7
    -- a.
    iff :: Bool -> Bool -> Bool
    iff p q = if p then not q else q
    -- b
    alpha :: a -> a
    alpha x = x

    --9
    zip31 :: [a] -> [b] -> [c] -> [(a, b, c)]
    zip31 _ _ [] = []
    zip31 _ [] _ = []
    zip31 [] _ _ = []
    zip31 (x : xs) (y : ys) (z : zs) = ((x, y, z) : (zip31 xs ys zs))

    zip32 :: [a] -> [b] -> [c] ->[(a, b, c)]
    zip32 xs ys zs = map (\((x, y), z) -> (x, y, z)) (zip (zip xs ys) zs)

    -}

--12
{-
    sumBin :: [Bool] -> [Bool] -> [Bool]
    sumBin [] ys = ys
    sumBin xs [] = xs
    sumBin (x : xs) (y : ys) = ((x /= y) : (sumBin (sumBin [x && y] xs) ys))

    mulBin :: [Bool] -> [Bool] -> [Bool]
    mulBin [] ys = []
    mulBin (True : xs)  ys = sumBin ys (mulBin xs (False : ys))
    mulBin (False : xs) ys = mulBin xs (False : ys)

    invertir :: [a] -> [a]
    invertir x = inver x []

    inver :: [a] -> [a] -> [a]
    inver [] ys = ys
    inver (x : xs) ys = inver xs (x : ys) 

    showBin :: [Bool] -> String
    showBin numero = map (\x -> if x == True then '1' else '0') (invertir numero)

    turnBin :: [Char] -> [Bool]
    turnBin numero = map (\x -> if x == '1' then True else False) (invertir numero)

    sumarBinario :: [Char] -> [Char] -> [Char]
    sumarBinario x y = showBin (sumBin (turnBin x) (turnBin y))

    prodBinario :: [Char] -> [Char] -> [Char]
    prodBinario x y = showBin (mulBin (turnBin x) (turnBin y))
-}

--13

divisores :: Int -> [Int]
divisores x = [y | y <- [1..x], mod x y == 0]

matches :: Int -> [Int] -> [Int]
matches x l = [y | y <- l, x == y]

cuadruplas :: Int -> [(Int, Int, Int, Int)]
cuadruplas n = [(a, b, c, d) | a <- [1..n], b <- [1..n], c <- [1..n], d <- [1..n], a^2 + b^2 == c^2 + d^2]

prodEscalar :: [Int] -> [Int] -> Int
prodEscalar l1 l2   | length l1 /= length l2 = -1
                    | otherwise =  sum (map (\(a, b) -> a * b) (zip l1 l2))