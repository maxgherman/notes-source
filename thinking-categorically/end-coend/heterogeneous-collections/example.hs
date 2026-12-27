{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}

module Main (main) where

import Data.Functor.Const (Const (..))
import Data.Maybe (maybeToList)

-- Existential wrapper
data Some f where
  Some :: f a -> Some f

-- Heterogeneous list
type HList f = [Some f]

-- Type-safe operations: map a natural transformation over every element
hmap :: (forall a. f a -> g a) -> HList f -> HList g
hmap nat = map (\(Some fa) -> Some (nat fa))

-- Helper to unwrap an HList of Const values into a regular list
unConstList :: HList (Const r) -> [r]
unConstList = map (\(Some (Const r)) -> r)

-- Natural transformations (work uniformly for any type `a`)
duplicate :: [a] -> [a]
duplicate xs = xs ++ xs

countElements :: [a] -> Const Int a
countElements = Const . length

-- A GADT that carries a Show dictionary alongside each value
data Box a where
  Box :: Show a => a -> Box a

showBox :: Box a -> Const String a
showBox (Box x) = Const (show x)

main :: IO ()
main = do
  -- 1. Heterogeneous list of Maybe values with different inner types
  let maybes :: HList Maybe
      maybes =
        [ Some (Just (42 :: Int))
        , Some (Just "hello")
        , Some (Nothing :: Maybe Bool)
        , Some (Just [1, 2, 3 :: Int])
        ]

  -- Transform the container `Maybe` -> `[]` -> `[]` -> `Const Int` using hmap
  let asLists  = hmap maybeToList maybes
      doubled  = hmap duplicate asLists
      counts   = hmap countElements doubled

  putStrLn "1. Transforming HList Maybe -> HList [] -> HList (Const Int):"
  putStrLn $ "   Original element counts: " ++ show (unConstList (hmap countElements asLists))
  putStrLn $ "   Doubled element counts:  " ++ show (unConstList counts)

  -- 2. Heterogeneous list of Show-able values mapped to Strings via Const
  let boxes :: HList Box
      boxes =
        [ Some (Box (42 :: Int))
        , Some (Box "hello")
        , Some (Box True)
        , Some (Box (3.14 :: Double))
        ]

      rendered :: HList (Const String)
      rendered = hmap showBox boxes

  putStrLn "\n2. Transforming HList Box -> HList (Const String):"
  putStrLn $ "   Rendered values: " ++ show (unConstList rendered)
