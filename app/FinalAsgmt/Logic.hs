module Logic where
import Types
import Text.Printf
import Data.List (sortBy)
import Data.Ord (comparing)

-- Sort Date
-- Convert DD-MM-YYYY to YYYYMMDD
comparableDate :: String -> String
comparableDate dateStr =
    let 
        -- Manually split string to avoid needing external libraries
        (day, rest) = break (== '-') dateStr
        (month, rest2) = break (== '-') (drop 1 rest)
        year = drop 1 rest2
    in 
        year ++ month ++ day

-- Sort Budget by Date (Ascending)
sortExpensesByDate :: Budget -> Budget
sortExpensesByDate budget = 
    sortBy (comparing (comparableDate . exDate)) budget

-- Function 1 : Split Bill
-- Split Bill Calculator
calculateSplit :: Double -> [String] -> [(String, Double)]
calculateSplit totalAmount names = 
    let 
        -- Avoid division by zero
        count = length names 
        numberOfPeople = if count == 0 then 1 else fromIntegral count
        sharePerPerson = totalAmount / numberOfPeople
    in 
        [(name, sharePerPerson) | name <- names]

-- Function 2 : Filtering
-- Filter Expenses
filterExpenses :: (Expense -> Bool) -> Budget -> Budget
filterExpenses criteria list = filter criteria list

-- Function 3 : Analytic
-- Filters the budget list by a specific category and sums the amounts.
totalByCategory :: Category -> Budget -> Double
totalByCategory targetCat budget = 
    let
        -- Get only the expenses for this category
        targetExpenses = filterExpenses (\e -> exCategory e == targetCat) budget
        
        -- Extract the amounts
        amounts = map exAmount targetExpenses
    in
        -- Sum them up
        sum amounts

-- Full Report
generateReport :: Budget -> [(Category, Double)]
generateReport budget =
    [ (cat, totalByCategory cat budget) | cat <- [Food .. Others] ]

-- Function 4 : Budget Check
-- Check Budget Status
checkBudgetStatus :: Double -> Double -> Maybe String
checkBudgetStatus totalSpent limit
    | totalSpent > limit        = Just "CRITICAL: You have exceeded your budget!"
    | totalSpent > (limit * 0.8) = Just "WARNING: You have used over 80% of your budget."
    | otherwise                 = Nothing

-- Function 5 : Split Bill Taxes
-- Calculate Tax based on user inputs
calculateTaxMultiplier :: Bool -> Bool -> Double
calculateTaxMultiplier hasSST hasServiceTax =
    let 
        sst = if hasSST then 0.06 else 0.0
        svc = if hasServiceTax then 0.10 else 0.0
    in 
        1.0 + sst + svc

-- if split evenly
-- take total amount, no of peoples and taxes
splitEvenly :: Double -> Int -> Bool -> Bool -> Double
splitEvenly total people hasSST hasServiceTax =
    let
        taxMult = calculateTaxMultiplier hasSST hasServiceTax
        grandTotal = total * taxMult
    in
        grandTotal / fromIntegral people

-- if split separately
calculateIndividualShare :: Double -> Bool -> Bool -> Double
calculateIndividualShare baseAmount hasSST hasServiceTax =
    let 
        multiplier = calculateTaxMultiplier hasSST hasServiceTax
    in 
        baseAmount * multiplier

-- Takes a list of (Name, BaseAmount) and Tax flags.
-- Returns a list of (Name, FinalAmount) with tax added.
calculateGroupSplit :: [(String, Double)] -> Bool -> Bool -> [(String, Double)]
calculateGroupSplit peopleAmounts hasSST hasServiceTax =
    let
        multiplier = calculateTaxMultiplier hasSST hasServiceTax
        -- Helper to apply tax to a single tuple
        applyTax (name, amt) = (name, amt * multiplier)
    in
        map applyTax peopleAmounts