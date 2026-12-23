{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE EmptyCase #-}

import Data.List (partition, nub, find)
import Data.Maybe (fromMaybe)

--------------------------------------------------------------------------------
-- Terminal Object (limit of empty diagram)
--------------------------------------------------------------------------------
data Terminal = Unit deriving (Show, Eq)
terminal :: a -> Terminal
terminal _ = Unit
terminalUniversal :: (a -> Terminal) -> [a] -> Bool
terminalUniversal f = all (\x -> f x == Unit)
exampleTerminal :: IO ()
exampleTerminal = do
  putStrLn "== Terminal Object =="
  print $ terminal "anything"
  print $ terminal (42 :: Int)
  print $ terminal [1::Int,2,3]

--------------------------------------------------------------------------------
-- Initial Object (colimit of empty diagram)
--------------------------------------------------------------------------------
data Void -- No constructors (uninhabited type)
absurd :: Void -> a
absurd v = case v of {} -- Empty case analysis
-- Note: Can't create examples since Void has no inhabitants
exampleInitial :: IO ()
exampleInitial = do
  putStrLn "== Initial Object =="
  putStrLn "Void type has no inhabitants - cannot construct examples"
  putStrLn "But absurd :: Void -> a works for any type a"

--------------------------------------------------------------------------------
-- Product (limit of discrete 2-object diagram)
--------------------------------------------------------------------------------
data Product a b = Product a b deriving (Show, Eq)
proj1 :: Product a b -> a; proj1 (Product a _) = a
proj2 :: Product a b -> b; proj2 (Product _ b) = b
factorThroughProduct :: (c -> a) -> (c -> b) -> c -> Product a b
factorThroughProduct f g c = Product (f c) (g c)
productUniversal :: (Eq a, Eq b) => (c -> a) -> (c -> b) -> (c -> Product a b) -> [c] -> Bool
productUniversal f g h = all (\x -> h x == factorThroughProduct f g x)
exampleProduct :: IO ()
exampleProduct = do
  putStrLn "== Product =="
  let f = length :: String -> Int
      g = head   :: String -> Char
  print $ factorThroughProduct f g "hello"

--------------------------------------------------------------------------------
-- Equalizer (limit of parallel arrows)
--------------------------------------------------------------------------------
newtype Equalizer a = Equalizer a deriving (Show, Eq)
equalizer :: Eq b => (a -> b) -> (a -> b) -> [a] -> [Equalizer a]
equalizer f g xs = [Equalizer x | x <- xs, f x == g x]
injectEqualizer :: Equalizer a -> a; injectEqualizer (Equalizer a) = a
equalizerFactors :: Eq b => (a -> b) -> (a -> b) -> (x -> a) -> x -> Bool
equalizerFactors f g q x = f (q x) == g (q x)
exampleEqualizer :: IO ()
exampleEqualizer = do
  putStrLn "== Equalizer =="
  let f x = x * x :: Int; g = (*2) :: Int -> Int; xs = [0..4]
  print (equalizer f g xs)

--------------------------------------------------------------------------------
-- Pullback (limit of a cospan)
--------------------------------------------------------------------------------
data Pullback a b = Pullback a b deriving (Show, Eq)
pullback :: Eq c => (a -> c) -> (b -> c) -> [a] -> [b] -> [Pullback a b]
pullback f g as bs = [Pullback a b | a <- as, b <- bs, f a == g b]
pullbackProj1 :: Pullback a b -> a; pullbackProj1 (Pullback a _) = a
pullbackProj2 :: Pullback a b -> b; pullbackProj2 (Pullback _ b) = b
examplePullback :: IO ()
examplePullback = do
  putStrLn "== Pullback =="
  let students = ["Alice","Bob","Carol"]
      courses  = ["Math","Physics","Art"]
      levelS = \case "Alice"->(3 :: Integer); "Bob"->2; "Carol"->3; _->0
      levelC = \case "Math"->3; "Physics"->2; "Art"->1; _->0
  print (pullback levelS levelC students courses)

--------------------------------------------------------------------------------
-- Coproduct (colimit of discrete 2-object diagram)
--------------------------------------------------------------------------------
inj1 :: a -> Either a b; inj1 = Left
inj2 :: b -> Either a b; inj2 = Right
factorFromCoproduct :: (a -> c) -> (b -> c) -> Either a b -> c
factorFromCoproduct = either
coproductUniversal :: Eq c => (a -> c) -> (b -> c) -> (Either a b -> c) -> [Either a b] -> Bool
coproductUniversal f g h = all test where
  test (Left a)  = h (Left a)  == f a
  test (Right b) = h (Right b) == g b
exampleCoproduct :: IO ()
exampleCoproduct = do
  putStrLn "== Coproduct =="
  let f n = "N:" ++ show (n :: Int); g s = "S:" ++ (s :: String)
      samples = [inj1 42, inj2 "hi"] :: [Either Int String]
  mapM_ (print . factorFromCoproduct f g) samples

--------------------------------------------------------------------------------
-- Generic saturation helper (used by Coequalizer and Pushout)
--------------------------------------------------------------------------------
saturate :: Eq t => [(t, t)] -> [[t]] -> [[t]]
saturate pairs cls =
  let step p = foldr merge p (pairs ++ map swap pairs)
      merge (x,y) acc =
        let (hit, rest) = partition (\c -> x `elem` c || y `elem` c) acc
        in case hit of
          []          -> acc
          [_]         -> acc
          (h:restHit) -> nub (concat (h:restHit)) : rest
      next = step cls
  in if eqPart cls next then cls else saturate pairs next
  where
    swap (x,y) = (y,x)
    eqPart p q = all (`inUpTo` q) p && all (`inUpTo` p) q
    inUpTo c = any (same c)
    same xs ys = length xs == length ys && all (`elem` ys) xs && all (`elem` xs) ys

--------------------------------------------------------------------------------
-- Coequalizer (colimit of parallel arrows) with saturation
--------------------------------------------------------------------------------
newtype Coequalizer b = Coequalizer { getClass :: [b] } deriving (Show, Eq)
coequalizerSat :: Eq b => (a -> b) -> (a -> b) -> [a] -> [b] -> [Coequalizer b]
coequalizerSat f g as bs =
  let gens = [(f a, g a) | a <- as]
      universe = nub (bs ++ map f as ++ map g as)
      base = [[x] | x <- universe]
  in map Coequalizer (saturate gens base)
coequalizerProjSat :: Eq b => [Coequalizer b] -> b -> Coequalizer b
coequalizerProjSat classes x = head [c | c@(Coequalizer ys) <- classes, x `elem` ys]
exampleCoequalizer :: IO ()
exampleCoequalizer = do
  putStrLn "== Coequalizer =="
  let f = id :: Int -> Int; g = (+2) :: Int -> Int; as = [1,2]; bs = [1..5]
  mapM_ print (coequalizerSat f g as bs)

--------------------------------------------------------------------------------
-- Pushout (colimit of a span) – includes saturation and image completion
--------------------------------------------------------------------------------
data Sum a b = InA a | InB b deriving (Eq, Show)
newtype PO a b = PO { getPOClass :: [Sum a b] } deriving (Eq, Show)
pushoutSat :: (Eq a, Eq b) => (c -> a) -> (c -> b) -> [c] -> [a] -> [b] -> [PO a b]
pushoutSat f g cs as bs =
  let gens = [(InA (f c), InB (g c)) | c <- cs]
      as' = nub (as ++ map f cs)
      bs' = nub (bs ++ map g cs)
      base = [[InA a] | a <- as'] ++ [[InB b] | b <- bs']
  in map PO (saturate gens base)
pushoutProjSat :: (Eq a, Eq b) => [PO a b] -> Sum a b -> PO a b
pushoutProjSat classes x = fromMaybe (error "Representative missing") $ find (\(PO xs) -> x `elem` xs) classes
examplePushout :: IO ()
examplePushout = do
  putStrLn "== Pushout =="
  let cs = [1,2]; as = [1,2,3,4]; bs = [2,3,5]; f = id :: Int -> Int; g = (+1) :: Int -> Int
  mapM_ print (pushoutSat f g cs as bs)

--------------------------------------------------------------------------------
-- Unified main
--------------------------------------------------------------------------------
main :: IO ()
main = do
  exampleTerminal
  exampleInitial
  exampleProduct
  exampleEqualizer
  examplePullback
  exampleCoproduct
  exampleCoequalizer
  examplePushout
