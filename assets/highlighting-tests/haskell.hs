-- Haskell syntax highlighting test

-- Line comments start with two dashes
-- TODO: keep this file in sync with haskell.lsh

-- | Doc comments also start with two dashes
module Main where

import qualified Data.List as List (intercalate)
import Prelude hiding (map, filter)

-- Block comments span multiple lines
{- This is
   a block comment -}

{- Block comments nest in Haskell, but LSH stops at the first -}
{-# LANGUAGE NamedFieldPuns #-}
{-# OPTIONS_GHC -Wall #-}

data Tree a = Leaf a | Node (Tree a) (Tree a)

-- Numbers
42
3.14
.5
1_000_000
1e10
1.5e-3
-5
0x1F
0xFF
0b1010
0o777

-- Constants
True
False

-- Strings and characters
"hello world"
"escapes: \" \\ \n \t \x41 \o101"
"line one \
   continued on the next line"
'a'
'\''
'\n'
'\101'

-- A lone quote starts a type variable, not a character literal
let f 'a = 'a in f

-- Control keywords
main = do
    let x = 1
    if x > 0 then print "positive" else print "non-positive"
    case x of
        0 -> putStrLn "zero"
        _ -> putStrLn "other"

-- Other keywords
class C a where
  method :: a -> a

instance C Int where
  method x = x

data Newtype = Newtype Int deriving (Show)

-- Types and constructors
maybeValue :: Maybe Int
maybeValue = Just 42

-- Function calls and definitions
foo :: Int -> Int
foo x = bar (x + 1)

bar :: Int -> Int
bar = \x -> x * 2

map (+ 1) [1, 2, 3]

-- Operators and identifiers with digits
result = x1 ++ "suffix" + 1

-- `--` followed by a symbol character is an operator, not a comment
x = a --> b
z = a --! bang
