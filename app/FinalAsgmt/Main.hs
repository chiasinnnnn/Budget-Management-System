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
            putStrLn "Goodbye!"
        
        _   -> do
            putStrLn "Invalid option, please try again."
            menuLoop username budget

-- Split Bill UI (Version 2)
splitBillUI :: Budget -> IO Budget
splitBillUI currentBudget = do
    putStrLn "\n--- Split Bill Calculator ---"
    putStrLn "A. Split Evenly (e.g. Total / 3)"
    putStrLn "B. Split Separately (Itemized)"
    putStr   "Choose Mode (A/B): "
    mode <- getLine
    
    case mode of
        "A" -> splitEvenlyUI currentBudget
        "B" -> splitSeparatelyUI currentBudget
        _   -> do 
            putStrLn "Invalid mode."
            return currentBudget

-- Split Evenly
splitEvenlyUI :: Budget -> IO Budget
splitEvenlyUI budget = do
    putStr "Enter Total Bill Amount: "
    amtStr <- getLine
    let amount = read amtStr :: Double
    
    putStr "How many people? "
    peopleStr <- getLine
    let people = read peopleStr :: Int
    
    (sst, svc) <- askTaxes
    
    let share = splitEvenly amount people sst svc
    
    printf "\nEach person pays: RM %.2f\n" share
    askToSave budget share

-- Split Separately
splitSeparatelyUI :: Budget -> IO Budget
splitSeparatelyUI budget = do
    putStr "Enter YOUR base spend amount: "
    amtStr <- getLine
    let amount = read amtStr :: Double
    
    (sst, svc) <- askTaxes
    
    let finalShare = calculateIndividualShare amount sst svc
    
    printf "\nYour total with tax is: RM %.2f\n" finalShare
    askToSave budget finalShare

-- Ask Taxes
askTaxes :: IO (Bool, Bool)
askTaxes = do
    putStr "Add 6% SST? (y/n): "
    sstInput <- getLine
    putStr "Add 10% Service Tax? (y/n): "
    svcInput <- getLine
    let sst = sstInput == "y"
    let svc = svcInput == "y"
    return (sst, svc)

-- Ask to save record
askToSave :: Budget -> Double -> IO Budget
askToSave currentBudget amount = do
    putStr "\nDo you want to save THIS amount to your expenses? (y/n): "
    ans <- getLine
    if ans == "y"
        then do
            putStr "Enter Description (e.g., Lunch split): "
            desc <- getLine
            -- Auto-categorize as Food or Others? Let's assume Food for now or ask.
            -- To keep it simple, we ask:
            putStr "Enter Category (Food, Transport, Entertainment, Study, Others): "
            catStr <- getLine
            let cat = read catStr :: Category
            
            putStr "Enter Date (DD-MM-YYYY): "
            date <- getLine
            
            let newExpense = Expense amount cat date desc
            putStrLn "Saved to your records!"
            return (newExpense : currentBudget)
        else do
            return currentBudget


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