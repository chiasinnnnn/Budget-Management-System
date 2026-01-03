module Logic where

import Types

import Data.List (groupBy, sortBy)
import Data.Ord (comparing)
import Data.Maybe (isJust)
import Data.Time.Format (parseTimeM, defaultTimeLocale)
import Data.Time.Calendar (Day, fromGregorian)
import Text.Printf (printf)
import Control.Monad (liftM2)

-- ==========================
-- Error Handling
-- ==========================
validateEntry :: Double -> String -> Either String Double
validateEntry amount dateStr
    | amount <= 0 = Left "Error: Amount must be positive."
    | not (isValidDate dateStr) = Left "Error: Invalid date format (DD-MM-YYYY)."
    | otherwise = Right amount

-- ==========================
-- Date Validation
-- ==========================
isValidDate :: String -> Bool
isValidDate dateStr = 
    isJust $ (parseTimeM True defaultTimeLocale "%d-%m-%Y" dateStr :: Maybe Day)

-- ==========================
-- Analysis Function
-- ==========================
-- Full Report
generateReport :: Budget -> String -> [(Category, Double)]
generateReport budget currentMonthStr =
    let categories = [Food, Grocery, Transport, Entertainment, Study, Others]
        monthlyExpenses = filter (\e -> isSameMonth (exDate e) currentMonthStr) budget

        toStats :: Category -> Expense -> Stats
        toStats targetCat (Expense amt cat _ _) 
            | cat == targetCat = Stats amt 1
            | otherwise        = mempty

        calculateTotal cat = totalSpent (foldMap (toStats cat) monthlyExpenses)
    in [(cat, calculateTotal cat) | cat <- categories, calculateTotal cat > 0]

-- Convert String to Date
parseDateForSort :: String -> Day
parseDateForSort str = 
    case parseTimeM True defaultTimeLocale "%d-%m-%Y" str of
        Just d -> d
        Nothing -> fromGregorian 2026 1 1

-- Sort Budget by Date (Ascending)
sortExpensesByDate :: Budget -> Budget
sortExpensesByDate budget = 
    sortBy (comparing (parseDateForSort . exDate)) budget

-- Check Budget Status
getBudgetStatus :: Double -> Double -> String
getBudgetStatus totalSpent limit
    | limit == 0 = "No budget limit set."
    | totalSpent > limit = "WARNING: You are OVER budget by RM " ++ printf "%.2f" (totalSpent - limit)
    | otherwise = "Budget Status: RM " ++ printf "%.2f" (limit - totalSpent) ++ " left."

-- ==========================
-- Split Bill 
-- ==========================
-- Calculate Tax based on user inputs
applyTax :: Double -> Bool -> Bool -> Double
applyTax amount sst svc = 
    let sstAmt = if sst then amount * 0.06 else 0
        svcAmt = if svc then amount * 0.10 else 0
    in amount + sstAmt + svcAmt

-- Handle Maybe Error
calculateTaxSafe :: Maybe Double -> Maybe Double -> Maybe Double
calculateTaxSafe val1 val2 = (+) <$> val1 <*> val2

-- if split evenly
-- take total amount, no of peoples and taxes
splitEvenly :: Double -> Int -> Bool -> Bool -> Double
splitEvenly total people sst svc = 
    applyTax total sst svc / fromIntegral people

-- if split separately
calculateIndividualShare :: Double -> Bool -> Bool -> Double
calculateIndividualShare amount sst svc = applyTax amount sst svc

-- Takes a list of (Name, BaseAmount) and Tax flags.
-- Returns a list of (Name, FinalAmount) with tax added.
calculateGroupSplit :: [(String, Double)] -> Bool -> Bool -> [(String, Double)]
calculateGroupSplit people sst svc = 
    (\(n, a) -> (n, applyTax a sst svc)) <$> people

-- ==========================
-- LIST HELPER 
-- ==========================
-- Replaces an item at a specific index
replaceAtIndex :: Int -> a -> [a] -> [a]
replaceAtIndex _ _ [] = []
replaceAtIndex 0 newVal (_:xs) = newVal : xs
replaceAtIndex n newVal (x:xs) = x : replaceAtIndex (n-1) newVal xs

-- ==========================
-- Debt Management
-- ==========================
-- Merge same name debts
consolidateDebts :: DebtList -> DebtList
consolidateDebts debts = 
    let sorted = sortBy (comparing dName) debts
        grouped = groupBy (\d1 d2 -> dName d1 == dName d2) sorted
        -- foldr1 (<>) forces the use of your custom Semigroup logic
    in map (foldr1 (<>)) grouped

-- Returns True if the expense date (DD-MM-YYYY) matches the target MM-YYYY
isSameMonth :: String -> String -> Bool
isSameMonth expenseDate targetMonthYear = 
    let 
        -- expenseDate is "20-12-2025"
        -- drop 3 removes the day ("20-") leaving "12-2025"
        expenseMonth = drop 3 expenseDate 
    in 
        expenseMonth == targetMonthYear