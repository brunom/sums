{-# LANGUAGE PatternSynonyms, ViewPatterns #-}

module Main (main) where
import GHC.Exts.Heap
import Data.Function ((&))

-- data Tree
--     = Leaf !Bool
--     | Node !Tree !Tree
data Tree
    = LeafFalse
    | LeafTrue
    | Node !Tree !Tree

isLeaf :: Tree -> Maybe Bool
isLeaf LeafTrue  = Just True
isLeaf LeafFalse = Just False
isLeaf _         = Nothing

pattern Leaf :: Bool -> Tree
pattern Leaf b <- (isLeaf -> Just b) where
    Leaf !True  = LeafTrue
    Leaf !False = LeafFalse

{-# COMPLETE Leaf, Node #-}

{-# NOINLINE make #-}
make :: Int -> Tree
make 0 = Leaf True
make n = Node (Leaf False) (make (n - 1))

foo :: Tree -> Bool
foo (Leaf b) = b
foo (Node l r) = foo l /= foo r

main :: IO ()
main =
    make 3 & \ !t ->
    getClosureData t >>= \cd ->
    print $ cd
