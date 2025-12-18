module Types where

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