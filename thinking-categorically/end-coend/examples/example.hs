{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- Combined runnable examples of Ends (∀) and Coends (∃)
-- Save as EndCoendExamples.hs and run with:  ghci EndCoendExamples.hs  OR  runghc EndCoendExamples.hs

import Data.Char (toUpper)

------------------------------------------------------------
-- 1. End Example: Natural Transformation (Nat(F,G) ≅ ∫_a Hom(F a, G a))
------------------------------------------------------------
newtype BoxF a = BoxF { unBoxF :: a }
newtype BoxG a = BoxG { unBoxG :: a }

-- Polymorphic (natural) transformation between BoxF and BoxG
natFG :: forall a. BoxF a -> BoxG a
natFG (BoxF x) = BoxG x

useNat :: Int
useNat = case natFG (BoxF (42 :: Int)) of BoxG n -> n

------------------------------------------------------------
-- 2. Coend Example: Existential Packaging  (∫^a (a, a -> String))
------------------------------------------------------------
-- Hide the concrete type but keep a Show constraint
data ShowPack where
  ShowPack :: Show a => a -> ShowPack

renderShowPack :: ShowPack -> String
renderShowPack (ShowPack x) = show x

showPackValues :: [ShowPack]
showPackValues = [ ShowPack (42 :: Int)
                 , ShowPack True
                 , ShowPack "hello"
                 ]

renderedShowPackValues :: [String]
renderedShowPackValues = map renderShowPack showPackValues

------------------------------------------------------------
-- 3. End: Polymorphic Identity (∀a. a -> a)
------------------------------------------------------------
endId :: forall a. a -> a
endId x = x

useEndIdInt :: Int
useEndIdInt = endId 10

useEndIdString :: String
useEndIdString = endId "cat"

------------------------------------------------------------
-- 4. Coend-Like Folding (store value + eliminator)
------------------------------------------------------------
-- Simulate a coend by storing a value plus an operation to forget its type except via a provided projector
data Pack where
  Pack :: (a -> String) -> a -> Pack

applyPack :: Pack -> String
applyPack (Pack showA x) = showA x

packValues :: [Pack]
packValues = [ Pack show (5 :: Int)
             , Pack show True
             , Pack (map toUpper) "abc"
             ]

renderPackValues :: [String]
renderPackValues = map applyPack packValues

------------------------------------------------------------
-- 5. End Expressing Parametricity (only trivial inhabitant without structure)
------------------------------------------------------------
consume :: forall a. a -> ()
consume _ = ()

------------------------------------------------------------
-- Pretty printing helpers
------------------------------------------------------------
section :: String -> IO ()
section title = putStrLn ("\n== " ++ title ++ " ==")

------------------------------------------------------------
-- main: run all demonstrations
------------------------------------------------------------
main :: IO ()
main = do
  section "End: Natural Transformation natFG"
  putStrLn ("natFG (BoxF 42) => " ++ show useNat)

  section "Coend: Existential ShowPack"
  putStrLn ("Rendered existential values: " ++ show renderedShowPackValues)

  section "End: Polymorphic Identity"
  putStrLn ("endId 10 => " ++ show useEndIdInt)
  putStrLn ("endId \"cat\" => " ++ show useEndIdString)

  section "Coend-Like Pack (value + eliminator)"
  putStrLn ("Rendered packed values: " ++ show renderPackValues)

  section "End Parametricity (consume)"
  putStrLn ("consume True => " ++ show (consume True))
  putStrLn ("consume 'x'  => " ++ show (consume 'x'))

  section "Summary"
  putStrLn "Ends correspond to universally quantified (rank-n) polymorphic functions."
  putStrLn "Coends correspond to existential packages hiding concrete types while retaining operations."
