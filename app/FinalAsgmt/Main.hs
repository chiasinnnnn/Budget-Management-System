module Main where

import System.IO
-- import Data.List.Split (splitOn)
import Text.Printf (printf)
-- import Data.List (sortBy)
import Text.Read (readMaybe)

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
    
    userExists <- doesUserExist username
    
    if userExists
        then do
            -- OLD USER: Load normally
            initialBudget <- loadBudget username
            initialLimit <- loadLimit username
            putStrLn $ "\nWelcome back, " ++ username ++ "!"
            menuLoop username initialBudget initialLimit
        else do
            -- NEW USER: Force Setup
            putStrLn $ "\nWelcome, " ++ username ++ "! Creating new account..."
            putStrLn "--- First Time Setup ---"
            putStrLn "To get started, please set your monthly budget limit."
            
            -- Force user to set limit
            limit <- askForLimitLoop
            
            -- Save the new limit immediately
            saveLimit username limit
            
            putStrLn "Setup complete! Entering menu..."
            -- Enter loop with empty budget and new limit
            menuLoop username [] limit

-- Valid Limit Input
askForLimitLoop :: IO Double
askForLimitLoop = getDoubleFromUser "Enter Monthly Limit (RM): "

-- Menu loop with updated budget
menuLoop :: String -> Budget -> Double -> IO ()
menuLoop username budget limit = do
    putStrLn $ "\n--- User: " ++ username ++ " ---"
    printf "Budget Left: RM %.2f (Limit: RM %.2f)\n" (calculateRemaining budget limit) limit
    putStrLn "1. Add New Expense"
    putStrLn "2. View All Expenses"
    putStrLn "3. View Spending Analysis"
    putStrLn "4. Split Bill Tool"
    putStrLn "5. Reset Monthly Budget"
    putStrLn "6. Save & Exit"
    putStrLn "================================="
    putStr   "Choose an option: "
    
    choice <- getLine
    
    case choice of
        "1" -> do
            newBudget <- addExpenseUI budget
            menuLoop username newBudget limit -- Loop with UPDATED list
            
        "2" -> do
            viewExpensesUI budget
            menuLoop username budget limit -- Loop with SAME list
            
        "3" -> do
            viewAnalysisUI budget limit
            menuLoop username budget limit
            
        "4" -> do
            newBudget <- splitBillUI username budget
            menuLoop username newBudget limit 
            
        "5" -> do
            newLimit <- askForLimitLoop
            saveLimit username newLimit
            menuLoop username budget newLimit

        "6" -> do
            saveBudget username budget
            putStrLn "Goodbye!"
        
        _   -> do
            putStrLn "Invalid option, please try again."
            menuLoop username budget limit

-- Menu Error Handling
getDoubleFromUser :: String -> IO Double
getDoubleFromUser prompt = do
    putStr prompt
    input <- getLine
    case readMaybe input of
        Just number -> return number
        Nothing     -> do
            putStrLn "Error: Please enter a valid number (e.g. 12.50)"
            getDoubleFromUser prompt

-- Category Selection
getCategoryFromUser :: IO Category
getCategoryFromUser = do
    putStrLn "Select Category:"
    putStrLn "1. Food"
    putStrLn "2. Grocery"
    putStrLn "3. Transport"
    putStrLn "4. Entertainment"
    putStrLn "5. Study"
    putStrLn "6. Others"
    putStr   "Enter Option (1-6): "
    
    input <- getLine
    case input of
        "1" -> return Food
        "2" -> return Grocery
        "3" -> return Transport
        "4" -> return Entertainment
        "5" -> return Study
        "6" -> return Others
        _   -> do
            putStrLn "Invalid option. Please try again."
            getCategoryFromUser

-- Calculate remaining for the menu header
calculateRemaining :: Budget -> Double -> Double
calculateRemaining budget limit = limit - sum (map exAmount budget)

-- View Expenses
viewExpensesUI :: Budget -> IO ()
viewExpensesUI budget = do
    putStrLn "\n--- Expenses (Sorted by Date) ---"
    if null budget
        then putStrLn "No expenses recorded."
        else do
            -- USE THE LOGIC FUNCTION TO SORT
            let sortedBudget = sortExpensesByDate budget
            mapM_ printExpense sortedBudget
    
    putStrLn "Press Enter to continue..."
    _ <- getLine
    return ()

-- View Analysis incl Budget
viewAnalysisUI :: Budget -> Double -> IO ()
viewAnalysisUI budget limit = do
    putStrLn "\n--- Spending Report ---"
    
    -- 1. Show Totals by Category
    let report = generateReport budget
    mapM_ (\(cat, total) -> printf "%-15s : RM %.2f\n" (show cat) total) report
    
    -- 2. Calculate Grand Total
    let grandTotal = sum (map snd report)
    putStrLn "-----------------------"
    printf "TOTAL SPENT     : RM %.2f\n" grandTotal
    
    -- 3. Check Budget Health (Monad Usage)
    putStrLn "-----------------------"
    putStrLn $ getBudgetStatus grandTotal limit
    putStrLn "-----------------------"

-- Split Bill UI (Version 3)
splitBillUI :: String -> Budget -> IO Budget
splitBillUI username currentBudget = do
    putStrLn "\n--- Split Bill Calculator ---"
    putStrLn "A. Split Evenly"
    putStrLn "B. Split Separately"
    putStr   "Choose Mode (A/B): "
    mode <- getLine
    
    case mode of
        "A" -> splitEvenlyUI currentBudget
        -- Pass Username to separate bill
        "B" -> splitSeparatelyUI username currentBudget
        _   -> return currentBudget

-- Option A: Split Evenly
splitEvenlyUI :: Budget -> IO Budget
splitEvenlyUI budget = do
    amount <- getDoubleFromUser "Total Amount: "

    putStr "People Count: "
    peopleStr <- getLine
    let people = read peopleStr :: Int
    
    (sst, svc) <- askTaxes
    
    let share = splitEvenly amount people sst svc
    
    printf "\nEach person pays: RM %.2f\n" share
    askToSave budget share

-- Option B: Split Separately
splitSeparatelyUI :: String -> Budget -> IO Budget
splitSeparatelyUI username budget = do
    -- STEP 1: Get Logged-in User's Amount DIRECTLY
    printf "Enter amount for YOU (%s): " username
    userAmt <- getDoubleFromUser "Amount: "
    
    -- STEP 2: Get Others Recursively
    putStrLn "Enter others (Type 'done' to finish): "
    othersList <- getMultipleInputs []
    
    -- STEP 3: Ask Taxes
    (sst, svc) <- askTaxes
    
    -- STEP 4: Calculate Results (Using Logic.hs functions)
    -- Calculate User's share
    let myShare = calculateIndividualShare userAmt sst svc
    -- Calculate Others' share
    let othersShare = calculateGroupSplit othersList sst svc
    
    putStrLn "\n--- Breakdown ---"
    -- Print User First
    printf "%-10s : RM %.2f (YOU)\n" username myShare
    -- Print Others
    mapM_ (\(name, total) -> printf "%-10s : RM %.2f\n" name total) othersShare
    
    -- STEP 5: Direct Save
    putStrLn "----------------------------------------"
    putStrLn "Save your share? (y/n): "
    ans <- getLine
    if ans == "y"
        then doSaveInternal myShare budget
        else return budget

-- Get Inputs Loop
getMultipleInputs :: [(String, Double)] -> IO [(String, Double)]
getMultipleInputs acc = do
    putStr "\nEnter Name (or 'done'): "
    name <- getLine
    if name == "done"
        then return (reverse acc) -- Return accumulated list
        else do
        amt <- getDoubleFromUser "Amount: "
        getMultipleInputs ((name, amt) : acc)

-- Ask Taxes
askTaxes :: IO (Bool, Bool)
askTaxes = do
    putStr "Add 6% SST? (y/n): "
    sst <- getLine
    putStr "Add 10% Service Tax? (y/n): "
    svc <- getLine
    return (sst == "y", svc == "y")

-- Ask to save record (Split Evenly)
askToSave :: Budget -> Double -> IO Budget
askToSave currentBudget amount = do
    putStr "Save this amount? (y/n): "
    ans <- getLine
    if ans == "y"
        then doSaveInternal amount currentBudget
        else return currentBudget

-- Save to database
doSaveInternal :: Double -> Budget -> IO Budget
doSaveInternal amount budget = do
    putStr "Enter Description: "
    desc <- getLine
    putStr "Enter Category (Food, Transport, Entertainment, Study, Others): "
    catStr <- getLine 
    putStr "Enter Date (DD-MM-YYYY): "
    date <- getLine
    
    let newExpense = Expense amount (read catStr) date desc
    putStrLn "Saved successfully!"
    return (newExpense : budget)

-- Add Expenses Function
addExpenseUI :: Budget -> IO Budget
addExpenseUI currentBudget = do
    putStrLn "--- Add New Expense ---"
    
    amt <- getDoubleFromUser "Enter Amount: "
    cat <- getCategoryFromUser

    putStr "Enter Date (DD-MM-YYYY): "
    date <- getLine
    putStr "Enter Description: "
    desc <- getLine
    
    let newExpense = Expense amt cat date desc
    putStrLn "Expense added successfully!"
    return (newExpense : currentBudget)

-- Print expenses
printExpense :: Expense -> IO ()
printExpense (Expense amt cat date desc) = 
    printf "[%s] %-15s : RM %.2f (%s)\n" date (show cat) amt desc