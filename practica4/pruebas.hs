-- ej1

data BinT a = Hoja | Nodo (BinT a) a (BinT a)

completo :: a -> Int -> BinT a
completo x 0 = Hoja
completo x i = Nodo y x y where y = completo x (i - 1)

balanceado :: a -> Int -> BinT a
balanceado x 0 = Hoja
balanceado x n  | izq == der    =   let y = balanceado x izq in Nodo y x y
                | otherwise     =   let a = (balanceado x izq) 
                                        b = (balanceado x der)
                                    in  Nodo a x b
                where
                    izq = div (n - 1) 2 
                    der = (n - 1) - izq

data BST a  = Hoja | Nodo (BST a) a (BST a)

minimumBST :: Ord a => BST a -> a
minimumBST Hoja = error "arbol vacio"
minimumBST (Nodo Hoja x _)  = x
minimumBST (Nodo izq x _)   = minimumBST izq  

maximumBST :: Ord a => BST a -> a
maximumBST Hoja = error "arbol vacio"
maximumBST (Nodo _ x Hoja)  = x
maximumBST (Nodo _ x der)   = BSTmaximumBST der

checkBST :: Ord a => BST a -> Bool
checkBST Hoja               = True
checkBST (Nodo Hoja x Hoja) = True
checkBST (Nodo  izq x Hoja) = (minimumBST izq) < x && checkBST izq
checkBST (Nodo Hoja x  der) = x < (maximumBST der) && checkBST der
checkBST (Nodo  izq x  der) = (minimumBST izq) < x && x < (maximumBST der) && checkBST izq && checkBST der

splitBST    :: Ord a => a -> BST a -> (BST a, BST a)
splitBST    x Hoja                              = (Hoja, Hoja)
splitBST    x (Nodo ramaIzq  val   ramaDer  )   = 
    if x < val
        then
            let
                (minT, majT) = splitBST x ramaIzq
            in
                (minT, (Nodo majT val ramaDer))
        else
            let
                (minT, majT) = splitBST x ramaDer
            in
                ((Nodo ramaIzq val minT), majT)

cvtBST2L    :: Ord a => BST a -> [a]
cvtBST2L    Hoja    = []
cvtBST2L    (Nodo izq val der) = (cvtBST2L izq) ++ [val] ++ (cvtBST2L)

memberAux   :: Ord a => a -> a -> BST a -> Bool
memberAux   x cand Hoja                 = x == cand
memberAux   x cand (Nodo izq val der)   | x <= val  = memberAux x   val     izq
                                        | otherwise = memberAux x   cand    der

member      :: Ord a => a -> BST a -> Bool
member      x Hoja  = False
member      x (Nodo izq val der) = memberAux x val (Nodo izq val der)

data Color = R | B
data RBTree a = Hoja | Nodo Color (RBTree a) a (RBTree a) 

balancear_RBT :: Ord a => RBTree a -> RBTree a

balancear_RBT (Nodo B (Nodo R (Nodo R a z b) y c) x d) = (Nodo R (Nodo B a z b) y (Nodo B c x d)) -- Ins. Ext. Izq.
balancear_RBT (Nodo B a x (Nodo R b y (Nodo R c z d))) = (Nodo R (Nodo B a x b) y (Nodo B c z d)) -- Ins. Ext. Der. 
balancear_RBT (Nodo B a x (Nodo R (Nodo R b z c) y d)) = (Nodo R (Nodo B a x b) z (Nodo B c y d)) -- Ins. Int. Izq.
balancear_RBT (Nodo B (Nodo R a y (Nodo R b z c)) x d) = (Nodo R (Nodo B a y b) z (Nodo B c x d)) -- Ins. Int. Der.
balancear_RBT t = t

makeBlack_RBT :: Ord a => RBTree a -> RBTree a
makeBlack_RBT Hoja = Hoja
makeBlack_RBT (Nodo _ izq val der) = Nodo B izq val der

insertar_RBT :: Ord a => RBTree a -> a -> RBTree a
insertar_RBT x t = makeBlack_RBT (insertar x t)
    where
        insertar x Hoja                 = Nodo R Hoja x Hoja
        insertar x (Nodo col izq val der)   | x < val   = balancear_RBT (Nodo col (insertar x izq) val der)
                                            | x > val   = balancear_RBT (Nodo col izq val (insertar x der))
                                            | otherwise = (Nodo col izq val der)

data T123 a = Null 
            | Nodo2 a       (T123 a) (T123 a)
            | Nodo3 a a     (T123 a) (T123 a) (T123 a)
            | Nodo4 a a a   (T123 a) (T123 a) (T123 a) (T123 a) 

data Color = R | B
data RBTree a = Hoja | Nodo Color (RBTree a) a (RBTree a) 

cvtRBT2T123 :: RBTree a -> T123 a
cvtRBT2T123 Hoja = Null
cvtRBT2T123 (Nodo R _ _ _) = error "raiz roja"
cvtRBT2T123 (Nodo B (Nodo R a x b) y (Nodo R c z d)) = Nodo4 x y z (cvtRBT2T123 a) (cvtRBT2T123 b) (cvtRBT2T123 c) (cvtRBT2T123 d)
cvtRBT2T123 (Nodo B (Nodo R a x b) y c)              = Nodo3 x y   (cvtRBT2T123 a) (cvtRBT2T123 b) (cvtRBT2T123 c)
cvtRBT2T123 (Nodo B a              x (Nodo R b y c)) = Nodo3 x y   (cvtRBT2T123 a) (cvtRBT2T123 b) (cvtRBT2T123 c)    
cvtRBT2T123 (Nodo B a              x b)              = Nodo2 x     (cvtRBT2T123 a) (cvtRBT2T123 b)