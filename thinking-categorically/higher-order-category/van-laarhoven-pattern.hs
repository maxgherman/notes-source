{-# LANGUAGE RankNTypes #-}

type VanLaarhoven s a = forall f. Functor f => (a -> f a) -> s -> f s

-- Identity functor for updates
newtype Identity a = Identity { runIdentity :: a }
instance Functor Identity where
  fmap f (Identity x) = Identity (f x)

-- Const functor for extraction
newtype Const c a = Const { getConst :: c }
instance Functor (Const c) where
  fmap _ (Const x) = Const x

-- Generic helpers for any Van Laarhoven lens
viewVL :: VanLaarhoven s a -> s -> a
viewVL vl s = getConst (vl Const s)

overVL :: VanLaarhoven s a -> (a -> a) -> s -> s
overVL vl f s = runIdentity (vl (Identity . f) s)

setVL :: VanLaarhoven s a -> a -> s -> s
setVL vl newA = overVL vl (const newA)

-- Example: focus on second element of a pair
secondVL :: VanLaarhoven (x, a) a
secondVL f (x, a) = (\a' -> (x, a')) <$> f a

-- Usage with Identity (update)
updateSecond :: a -> (x, a) -> (x, a)
updateSecond newA pair = runIdentity (secondVL (Identity . const newA) pair)

-- Usage with Const (extract)
getSecond :: (x, a) -> a
getSecond pair = getConst (secondVL Const pair)

-- Composition of Van Laarhoven encodings
composeVL :: VanLaarhoven b c -> VanLaarhoven a b -> VanLaarhoven a c
composeVL bc ab = \f -> ab (bc f)

-- Identity
idVL :: VanLaarhoven a a
idVL f = f

-- Example: nested structure access
data Company = Company { lead :: Person } deriving (Show)
data Person = Person { address :: Address } deriving (Show)
data Address = Address { street :: String } deriving (Show)

-- Individual accessors
leadVL :: VanLaarhoven Company Person
leadVL f c = (\p -> c { lead = p }) <$> f (lead c)

addressVL :: VanLaarhoven Person Address
addressVL f p = (\a -> p { address = a }) <$> f (address p)

streetVL :: VanLaarhoven Address String
streetVL f a = (\s -> a { street = s }) <$> f (street a)

-- Composed accessor: company -> lead's street
leadStreetVL :: VanLaarhoven Company String
leadStreetVL = composeVL streetVL
             $ composeVL addressVL
             $ leadVL

main :: IO ()
main = do
  let pair = ("answer", 42 :: Int)
  putStrLn $ "Original pair: " ++ show pair
  putStrLn $ "getSecond:     " ++ show (getSecond pair)
  putStrLn $ "updateSecond:  " ++ show (updateSecond 99 pair)

  putStrLn $ "idVL view:     " ++ show (viewVL idVL (10 :: Int))
  putStrLn $ "idVL over:     " ++ show (overVL idVL (+ 5) (10 :: Int))

  let company = Company (Person (Address "123 Main St"))
  putStrLn $ "Original company: " ++ show company
  putStrLn $ "Lead's street:    " ++ viewVL leadStreetVL company
  putStrLn $ "Updated company:  " ++ show (setVL leadStreetVL "456 Oak Ave" company)
