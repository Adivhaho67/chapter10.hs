---------------------------------------------------------
-- HC10T1: ShowSimple Type Class
---------------------------------------------------------
data PaymentMethod = Cash | Card | Cryptocurrency
    deriving (Show, Eq)

class ShowSimple a where
    showSimple :: a -> String

instance ShowSimple PaymentMethod where
    showSimple Cash = "Cash"
    showSimple Card = "Card"
    showSimple Cryptocurrency = "Cryptocurrency"

---------------------------------------------------------
-- HC10T2: Summable Type Class
---------------------------------------------------------
class Summable a where
    sumUp :: [a] -> a

instance Summable Int where
    sumUp = sum

---------------------------------------------------------
-- HC10T3: Comparable Type Class
---------------------------------------------------------
data Blockchain = Bitcoin | Ethereum | Cardano
    deriving (Show, Eq)

class Comparable a where
    compareWith :: a -> a -> Ordering

instance Comparable Blockchain where
    compareWith Bitcoin Bitcoin   = EQ
    compareWith Bitcoin _         = LT
    compareWith Ethereum Bitcoin  = GT
    compareWith Ethereum Ethereum = EQ
    compareWith Ethereum Cardano  = LT
    compareWith Cardano Cardano   = EQ
    compareWith Cardano _         = GT

---------------------------------------------------------
-- HC10T4: Eq Instance for Box
---------------------------------------------------------
data Box a = Empty | Has a
    deriving (Show)

instance (Eq a) => Eq (Box a) where
    Empty == Empty = True
    Has x == Has y = x == y
    _ == _         = False

---------------------------------------------------------
-- HC10T5: ShowDetailed Type Class
---------------------------------------------------------
data User = User { userName :: String, userAge :: Int }

class ShowDetailed a where
    showDetailed :: a -> String

instance ShowDetailed User where
    showDetailed (User n a) = "User: " ++ n ++ ", Age: " ++ show a

---------------------------------------------------------
-- HC10T6: Mutual Recursion in Eq for Blockchain
---------------------------------------------------------
instance Eq Blockchain where
    a == b = not (a /= b)
    a /= b = compareWith a b /= EQ

---------------------------------------------------------
-- HC10T7: Convertible Type Class
---------------------------------------------------------
class Convertible a b where
    convert :: a -> b

instance Convertible PaymentMethod String where
    convert = showSimple

---------------------------------------------------------
-- HC10T8: AdvancedEq Subclass of Eq
---------------------------------------------------------
class Eq a => AdvancedEq a where
    compareEquality :: a -> a -> Bool

instance AdvancedEq Int where
    compareEquality = (==)

---------------------------------------------------------
-- HC10T9: MinMax Type Class
---------------------------------------------------------
class MinMax a where
    minValue :: a
    maxValue :: a

instance MinMax Int where
    minValue = minBound
    maxValue = maxBound

---------------------------------------------------------
-- HC10T10: Concatenatable Type Class
---------------------------------------------------------
class Concatenatable a where
    concatWith :: a -> a -> a

instance Concatenatable [Char] where
    concatWith = (++)

---------------------------------------------------------
-- MAIN FUNCTION (tests all tasks)
---------------------------------------------------------
main :: IO ()
main = do
    putStrLn "HC10T1: ShowSimple"
    print (showSimple Cash)
    print (showSimple Card)

    putStrLn "\nHC10T2: Summable"
    print (sumUp [1,2,3,4,5] :: Int)

    putStrLn "\nHC10T3: Comparable"
    print (compareWith Bitcoin Ethereum)
    print (compareWith Cardano Bitcoin)

    putStrLn "\nHC10T4: Eq Box"
    print (Has 5 == Has 5)
    print (Empty == Empty)
    print (Has 5 == Empty)

    putStrLn "\nHC10T5: ShowDetailed"
    let u = User "Alice" 30
    putStrLn (showDetailed u)

    putStrLn "\nHC10T6: Mutual Recursion Eq Blockchain"
    print (Bitcoin == Bitcoin)
    print (Ethereum /= Cardano)

    putStrLn "\nHC10T7: Convertible"
    print (convert Cryptocurrency :: String)

    putStrLn "\nHC10T8: AdvancedEq"
    print (compareEquality 10 10)
    print (compareEquality 10 5)

    putStrLn "\nHC10T9: MinMax"
    print (minValue :: Int)
    print (maxValue :: Int)

    putStrLn "\nHC10T10: Concatenatable"
    print (concatWith "Hello, " "World!")
