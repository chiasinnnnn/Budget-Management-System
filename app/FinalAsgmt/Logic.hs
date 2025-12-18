module Logic where

import Types

import Data.List (sortBy)
import Data.Ord (comparing)
import Data.Time.Format (parseTimeM, defaultTimeLocale)
import Data.Time.Calendar (Day)
import Text.Printf (printf)

-- | Sort Date
-- Sort Budget by Date (Ascending)
sortExpensesByDate :: Budget -> Budget
sortExpensesByDate budget = 
    sortBy (comparing exDate) budget

-- | Date Validation
isValidDate :: String -> Bool
isValidDate dateStr = 
    case (parseTimeM True defaultTimeLocale "%d-%m-%Y" dateStr :: Maybe Day) of
        Just _  -> True
        Nothing -> False

-- | Analysis Function
-- Full Report
generateReport :: Budget -> [(Category, Double)]
generateReport budget =
    let categories = [Food, Grocery, Transport, Entertainment, Study, Others]
        calculateTotal cat = sum [exAmount e | e <- budget, exCategory e == cat]
    in [(cat, calculateTotal cat) | cat <- categories, calculateTotal cat > 0]

-- Check Budget Status
getBudgetStatus :: Double -> Double -> String
getBudgetStatus totalSpent limit
    | limit == 0 = "No budget limit set."
    | totalSpent > limit = "WARNING: You are OVER budget by RM " ++ printf "%.2f" (totalSpent - limit)
    | otherwise = "Budget Status: RM " ++ printf "%.2f" (limit - totalSpent) ++ " left."

-- | Split Bill 
-- Calculate Tax based on user inputs
applyTax :: Double -> Bool -> Bool -> Double
applyTax amount sst svc = 
    let sstAmt = if sst then amount * 0.06 else 0
        svcAmt = if svc then amount * 0.10 else 0
    in amount + sstAmt + svcAmt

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
    map (\(n, a) -> (n, applyTax a sst svc)) people