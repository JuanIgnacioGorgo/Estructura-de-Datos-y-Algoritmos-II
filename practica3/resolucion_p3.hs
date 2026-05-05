-- para interpretar
-- clear && ghci pruebas.hs

-- ej1

type Color = (Float, Float, Float)

mezclar :: Color -> Color -> Color
mezclar (r1, g1, b1) (r2, g2, b2) = (p r1 r2, p g1 g2, p b1 b2) where p x y = (x + y) / 2

-- ej2
{-
    type Linea = (String, Int)

    vacia :: Linea -> Bool
    vacia (xs, _) = length xs == 0

    moverIzq :: Linea -> Linea
    moverIzq (xs, p) = (xs, if p == 0 then 0 else p - 1)

    moverDer :: Linea -> Linea
    moverDer (xs, p) = (xs, if p == length xs then p else p + 1)

    moverIni :: Linea -> Linea
    moverIni (xs, _) = (xs, 0)

    moverFin :: Linea -> Linea
    moverFin (xs, _) = (xs, length xs)

    anexar :: Char -> Linea -> Linea
    anexar c (xs, p) = ((c : xs), p + 1)

    borrar :: Linea -> Linea
    borrar ((x : xs), 1) = (xs, 1)
    borrar ((x : xs), p) = anexar x (borrar (xs, p - 1))

    insertar :: Char -> Linea -> Linea
    insertar c ((x : xs), 0) = ((c : xs), 1)
    insertar c ((x : xs), p) = anexar x (insertar c (xs, p - 1))-}

-- ej3 falta terminar
{-
    data CList a = EmptyCL | CUnit a | Consnoc a (CList a) a

    isEmpty ::  CList a -> Bool
    isEmpty EmptyCL          = True
    isEmpty _                = False

    isCUnit ::  CList a -> Bool
    isCUnit (CUnit a)        = True
    isCUnit _                = False

    headCL  ::  CList a ->  a
    headCL  EmptyCL          = error "Lista Vacia"
    headCL  (CUnit x)        = x
    headCL  (Consnoc x _ _)  = x

    tailCL ::   CList a -> CList a
    tailCL  EmptyCL          = error "Lista Vacia"
    tailCL  (CUnit _)        = EmptyCL
    tailCL  (Consnoc _ xs y) = if (isEmpty xs) then CUnit y else Consnoc (headCL xs) (tailCL xs) y

    reverseCL   :: CList a -> CList a
    reverseCL   EmptyCL             = EmptyCL
    reverseCL   (CUnit x)           = (CUnit x)
    reverseCL    (Consnoc x xs y)    = (Consnoc y (reverseCL xs) x)

    consCL  :: a -> CList a -> CList a
    consCL  x EmptyCL            = (CUnit x)
    consCL  x (CUnit y)          = (Consnoc x EmptyCL y)
    consCL  x (Consnoc y ys z)   = (Consnoc x (consCL y ys) z)

    lToCL   :: [a] -> CList a
    lToCL   []       = EmptyCL
    lToCL   [x]      = CUnit x
    lToCl   (x : xs) = consCL x (lToCL xs)

    mapCL   :: (a -> b) -> CList a -> CList b
    mapCL   f EmptyCL            = EmptyCL
    mapCL   f (CUnit x)          = (CUnit (f x))
    mapCL   f (Consnoc x xs y)   = (Consnoc (f x) (mapCL f xs) (f y))

    initsCL :: CList a -> CList (CList a)
    initsCL EmptyCL = CUnit (EmptyCL)
    initsCL xs      = Consnoc EmptyCL (mapCL (consCL (headCL xs)) (initsCL (tailCL xs))) xs -}

-- ej4

data Exp = Lit Int | Add Exp Exp | Sub Exp Exp | Prod Exp Exp | Div Exp Exp

instance Show Exp where
  show (Lit x)     = show x
  show (Add x y)   = "(" ++ show x ++ " + " ++ show y ++ ")"
  show (Sub x y)   = "(" ++ show x ++ " - " ++ show y ++ ")"
  show (Prod x y)  = "(" ++ show x ++ " * " ++ show y ++ ")"
  show (Div x y)   = "(" ++ show x ++ " / " ++ show y ++ ")"

eval :: Exp -> Int
eval (Lit    x)     = x
eval (Add    x y)   = (eval x) + (eval y)
eval (Sub    x y)   = (eval x) - (eval y)
eval (Prod   x y)   = (eval x) * (eval y)   
eval (Div    x y)   = div (eval x) (eval y)

-- ej5
type Stack = [Exp]

parse :: String -> [String]
parse [] = [""]
parse (' ' : xs)    = "" : parse xs
parse (x : xs)      = if ys == [""] then [[x]] else (x : head ys) : (tail ys) where ys = parse xs

parseRPNaux :: [String] -> Stack -> Exp
parseRPNaux [] (y : ys) = y
parseRPNaux ("+"  : xs) (x : (y : ys)) = parseRPNaux xs ((Add   y x)    : ys)  
parseRPNaux ("-"  : xs) (x : (y : ys)) = parseRPNaux xs ((Sub   y x)    : ys)
parseRPNaux ("*"  : xs) (x : (y : ys)) = parseRPNaux xs ((Prod  y x)    : ys)
parseRPNaux ("/"  : xs) (x : (y : ys)) = parseRPNaux xs ((Div   y x)    : ys)
parseRPNaux (x    : xs) ys             = parseRPNaux xs ((Lit (read x)) : ys)

parseRPN :: String -> Exp
parseRPN xs = parseRPNaux (parse xs) []

evalRPN  :: String ->   Int
evalRPN xs = eval (parseRPN xs)