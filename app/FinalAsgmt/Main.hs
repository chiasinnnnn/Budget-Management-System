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
            newBudget <- splitBillUI username budget
            menuLoop username newBudget
            
        "5" -> do
            -- SAVE DATA: Write to file before exiting
            saveBudget username budget
            putStrLn "Goodbye!"
        
        _   -> do
            putStrLn "Invalid option, please try again."
            menuLoop username budget

-- Split Bill UI (Version 3)
splitBillUI :: String -> Budget -> IO Budget
splitBillUI username currentBudget = do
    putStrLn "\n--- Split Bill Calculator ---"
    putStrLn "A. Split Evenly (Exp. Total / 3)"
    putStrLn "B. Split Separately (Itemized)"
    putStr   "Choose Mode (A/B): "
    mode <- getLine
    
    case mode of
        "A" -> splitEvenlyUI currentBudget
        -- Pass Username to separate bill
        "B" -> splitSeparatelyUI username currentBudget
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
splitSeparatelyUI :: String -> Budget -> IO Budget
splitSeparatelyUI username budget = do
    putStrLn "\n--- Itemized Bill Entry ---"
    putStrLn "Enter items for each person. Type 'done' as name to finish."
    
    -- 1. Recursively get list of inputs from user
    rawList <- getMultipleInputs []
    
    if null rawList
        then do
            putStrLn "No items entered."
            return budget
        else do
            -- 2. Ask for Tax info once
            (sst, svc) <- askTaxes
            
            -- 3. Calculate Final Totals using PURE Logic
            let finalResult = calculateGroupSplit rawList sst svc
            
            putStrLn "\n--- Final Bill Breakdown ---"
            mapM_ (\(name, total) -> printf "%-10s : RM %.2f\n" name total) finalResult
            
            -- 4. Pass username to save THEIR share
            saveMyShareSmart username budget finalResult

-- Get Inputs Loop
getMultipleInputs :: [(String, Double)] -> IO [(String, Double)]
getMultipleInputs acc = do
    putStr "\nEnter Person Name (or 'done'): "
    name <- getLine
    if name == "done"
        then return (reverse acc) -- Return accumulated list
        else do
            putStr ("Enter " ++ name ++ "'s Base Amount: ")
            amtStr <- getLine
            let amount = read amtStr :: Double
            -- Recursive call adding new item to accumulator
            getMultipleInputs ((name, amount) : acc)

-- Save My Share
-- Looks up the user's name in the calculated list and saves it to the budget.
saveMyShareSmart :: String -> Budget -> [(String, Double)] -> IO Budget
saveMyShareSmart username budget groupTotals = do
    putStrLn "----------------------------------------"
    -- 1. Try to Auto-Detect
    case lookup username groupTotals of
        -- CASE A: We found 'Chia' in the list!
        Just myAmount -> do
            printf "Auto-detected your share (%s): RM %.2f\n" username myAmount
            putStr "Save this to your history? (y/n): "
            ans <- getLine
            if ans == "y"
                then doSaveInternal myAmount budget
                else return budget
        
        -- CASE B: Username not found (Maybe you used a nickname?)
        Nothing -> do
            putStrLn $ "Your username '" ++ username ++ "' was not found in the list."
            putStr "Did you enter a different name for yourself? (y/n): "
            ans <- getLine
            if ans == "y"
                then do
                    putStr "Which name is yours? "
                    aliasName <- getLine
                    case lookup aliasName groupTotals of
                        Just amt -> do
                            printf "Found '%s': RM %.2f\n" aliasName amt
                            doSaveInternal amt budget
                        Nothing -> do
                            putStrLn "Name still not found. Returning to menu."
                            return budget
                else return budget

-- Avoid code duplication
doSaveInternal :: Double -> Budget -> IO Budget
doSaveInternal amount budget = do
    putStr "Enter Description: "
    desc <- getLine
    putStr "Enter Category (Food, Transport, Entertainment, Study, Others): "
    catStr <- getLine
    let cat = read catStr :: Category
    putStr "Enter Date (DD-MM-YYYY): "
    date <- getLine
    
    let newExpense = Expense amount cat date desc
    putStrLn "Saved successfully!"
    return (newExpense : budget)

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