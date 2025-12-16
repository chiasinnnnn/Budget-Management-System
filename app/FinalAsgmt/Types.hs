module Types where

-- For Grouping Purpose
data Category = Food | Transport | Entertainment | Study | Others
    deriving (Show, Read, Eq, Enum) 

-- Record type
data Expense = Expense {
    exAmount      :: Double,
    exCategory    :: Category,
    exDate        :: String, -- Format "DD-MM-YYYY"
    exDescription :: String
} deriving (Show, Read, Eq)

-- Save in database as list
type Budget = [Expense]