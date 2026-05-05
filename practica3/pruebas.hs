-- calculadora de circuito

data Exp = Res Float | Serie Exp Exp | Paralelo Exp Exp

(.//) :: Float -> Float -> Float
x .// y = (x * y) / (x + y)

infixl 7 .//

inver :: [String] -> [String] -> [String]
inver []  ys            = ys
inver ["("] ys          = (")" : ys)
inver [")"] ys          = ("(" : ys)
inver [x]   ys          = (x : ys)
inver ("(" : xs) ys     =  inver xs  (")" : ys)
inver (")" : xs) ys     =  inver xs  ("(" : ys)
inver (x : xs)ys        =  inver xs  (x : ys)

invertir :: [String] -> [String]
invertir x = (inver x [])

separar :: String -> [String]
separar [] = [""]
separar (' ' : xs) = ("" : separar xs)
separar (x : xs)   = if ys == [""] then [[x]] else ((x : head ys) : tail ys) where ys = separar xs

posFix :: [String] -> [String] -> [String]
-- casos base

-- casos inductivos

posFix  ('x' : xs) ys