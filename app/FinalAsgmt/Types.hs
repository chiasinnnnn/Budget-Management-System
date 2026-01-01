module Types where

import Data.Monoid

-- | Category of Expenses
data Category = Food | Grocery | Transport | Entertainment | Study | Others
    deriving (Show, Read, Eq, Ord) 

-- | Expense Record
data Expense = Expense {
    exAmount      :: Double,
    exCategory    :: Category,
    exDate        :: String,
    exDescription :: String
} deriving (Show, Read)

-- New Data Type: Debt
data Debt = Debt {
    dName   :: String,
    dAmount :: Double,
    dDate   :: String
} deriving (Show, Read)

-- Save this as a separate list
type Budget = [Expense]
type DebtList = [Debt]

-- A custom type to track total spent and count of items
data Stats = Stats { 
    totalSpent :: Double, 
    itemCount :: Int 
} deriving (Show)

instance Semigroup Stats where
    (Stats a1 c1) <> (Stats a2 c2) = Stats (a1 + a2) (c1 + c2)

instance Monoid Stats where
    mempty = Stats 0 0

-- Define how to combine two Debt records for the SAME person
instance Semigroup Debt where
    (Debt n1 a1 d1) <> (Debt n2 a2 d2) 
        | n1 == n2  = Debt n1 (a1 + a2) d1 -- Combine amounts if name matches
        | otherwise = Debt n1 a1 d1        -- Keep first if names differ (simplification)