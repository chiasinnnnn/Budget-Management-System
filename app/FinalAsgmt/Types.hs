module Types where

-- For Grouping Purpose
data Category = Food | Grocery | Transport | Entertainment | Study | Others
    deriving (Show, Read, Eq, Enum) 

-- Record type
data Expense = Expense {
    exAmount      :: Double,
    exCategory    :: Category,
    exDate        :: String,
    exDescription :: String
} deriving (Show, Read, Eq)

-- Save in database as list
type Budget = [Expense]

-- New Data Type: Debt
data Debt = Debt {
    dName   :: String,
    dAmount :: Double,
    dDate   :: String
} deriving (Show, Read, Eq)

-- Save this as a separate list
type DebtList = [Debt]