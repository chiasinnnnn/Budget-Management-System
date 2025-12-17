module Main where

import System.IO
-- import Data.List.Split (splitOn)
import Text.Printf (printf)

import Types
import Logic 
import Storage 

-- Menu IO
main :: IO ()
main = do
    -- Setup buffering so prompts appear immediately
    hSetBuffering stdout NoBuffering
    putStrLn "================================="
    putStrLn "      SaveLah : Budget App       "
    putStrLn "================================="

    putStr "Enter your username to login: "
    username <- getLine
    
    -- Load data from file
    initialBudget <- loadBudget username

    -- Start the loop with loaded data
    menuLoop username initialBudget

-- Menu loop with updated budget
menuLoop :: String -> Budget -> IO ()
menuLoop username budget = do
    putStrLn $ "\n--- User: " ++ username ++ " ---"
    putStrLn "1. Add New Expense"
    putStrLn "2. View All Expenses"
    putStrLn "3. View Spending Analysis"
    putStrLn "4. Split Bill Tool (Calculator)"
    putStrLn "5. Exit"
    putStrLn "================================="
    putStr   "Choose an option: "
    
    choice <- getLine
    
    case choice of
        "1" -> do
            newBudget <- addExpenseUI budget
            menuLoop username newBudget -- Loop with UPDATED list
            
        "2" -> do
            viewExpensesUI budget
            menuLoop username budget -- Loop with SAME list
            
        "3" -> do
            putStrLn "\n--- Spending Report ---"
            let report = generateReport budget
            mapM_ (\(cat, total) -> printf "%-15s : RM %.2f\n" (show cat) total) report
            menuLoop username budget
            
        "4" -> do
            newBudget <- splitBillUI budget
            menuLoop username newBudget
            
        "5" -> do
            -- SAVE DATA: Write to file before exiting
            saveBudget username budget
            putStrLn "Goodbye!."
        
        _   -> do
            putStrLn "\nInvalid option, please try again."
            menuLoop username budget

-- Split String
splitBy :: Char -> String -> [String]
splitBy _ "" = []
splitBy delimiter str = 
    let (first, rest) = break (== delimiter) str
    in first : case rest of
        [] -> []
        (_:x) -> splitBy delimiter x

-- Split Bill function
splitBillUI :: IO ()
splitBillUI = do
    putStrLn "\n--- Split Bill Calculator ---"
    
    putStr "Enter Total Bill Amount (Exp. 50.00): "
    amountStr <- getLine
    let amount = read amountStr :: Double 
    
    putStr "Enter Names (comma separated. Exp. Ali,Bob,Cathy): "
    namesStr <- getLine
    let names = splitBy "," namesStr 
    
    let result = calculateSplit amount names
    
    putStrLn "\n--- Amount Per Person ---"
    mapM_ (\(name, share) -> printf "%-10s : RM %.2f\n" name share) result
    
    putStrLn "-------------------------"
    putStrLn "Press Enter to return to menu..."
    _ <- getLine
    return ()

-- Add Expenses Function
addExpenseUI :: Budget -> IO Budget
addExpenseUI currentBudget = do
    putStrLn "\n--- Add New Expense ---"
    
    putStr "Enter Amount: "
    amtStr <- getLine
    let amt = read amtStr :: Double
    
    putStr "Enter Category (Food, Transport, Entertainment, Study, Others): "
    catStr <- getLine
    let cat = read catStr :: Category 
    
    putStr "Enter Date (DD-MM-YYYY): "
    date <- getLine
    
    putStr "Enter Description: "
    desc <- getLine
    
    -- Create the new record
    let newExpense = Expense amt cat date desc
    
    putStrLn "Expense added successfully!"
    return (newExpense : currentBudget) -- Add to front of list

-- View Expenses
viewExpensesUI :: Budget -> IO ()
viewExpensesUI budget = do
    putStrLn "\n--- Current Expenses ---"
    if null budget
        then putStrLn "No expenses recorded yet."
        else mapM_ printExpense budget
    
    putStrLn "Press Enter to continue..."
    _ <- getLine
    return ()

-- Print expenses
printExpense :: Expense -> IO ()
printExpense (Expense amt cat date desc) = 
    printf "[%s] %-15s : RM %.2f (%s)\n" date (show cat) amt desc