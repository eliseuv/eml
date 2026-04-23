module MyLib
  ( ENum (..),
    EFunc (..),
    numeric,
    euler,
    drawEFunc,
    exponential,
    evalFunc,
  )
where

import Data.Tree (Tree (Node), drawTree)

data ENum = One | Eml ENum ENum
  deriving (Show, Read, Eq, Ord)

-- | Convert ENum to a standard Tree String for display
toTree :: ENum -> Tree String
toTree One = Node "One" []
toTree (Eml l r) = Node "Eml" [toTree l, toTree r]

-- | Returns a string representation of ENum as a 2D text tree
drawEFunc :: ENum -> String
drawEFunc = drawTree . toTree

-- >>> putStrLn $ drawEFunc euler

-- | Numerical evaluation
numeric :: (Floating a) => ENum -> a
numeric One = 1
numeric (Eml x y) = subtract (log $ numeric y) (exp $ numeric x)

-- >>> numeric One
-- 1.0

-- >>> numeric euler
-- 2.718281828459045
euler :: ENum
euler = Eml One One

-- | Approach 1: Defining a function natively in Haskell.
-- We use a regular Haskell variable `x` and place it in the leaf.
exponential :: ENum -> ENum
exponential x = Eml x One

-- | Represents a mathematical function with a variable 'Var' in the leaf
data EFunc = Var | FOne | FEml EFunc EFunc
  deriving (Show, Read, Eq, Ord)

-- | Approach 2: Using the Abstract Syntax Tree (AST) `EFunc` we defined above.
-- Here we can substitute a given `ENum` into any `Var` leaf.
evalFunc :: EFunc -> ENum -> ENum
evalFunc Var val = val
evalFunc FOne _ = One
evalFunc (FEml l r) val = Eml (evalFunc l val) (evalFunc r val)
