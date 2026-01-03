module Main where

import System.IO
import Text.Printf (printf)
import Data.Monoid (mconcat)
import Text.Read (readMaybe)
import Control.Monad ((>=>), void)
import Data.Char (isSpace)
import Data.List (dropWhileEnd)
import Data.Monoid (Sum(..), getSum)
import Control.Applicative ((*>), (<*)) 
import Data.Time.Clock (getCurrentTime)
import Data.Time.Calendar (toGregorian)
import Data.Time.LocalTime (getCurrentTimeZone, utcToLocalTime, localDay)

import Types
import Logic 
import Storage 

-- ==========================================
-- Menu IO
-- ==========================================
main :: IO ()
main = 
    -- Setup buffering so prompts appear immediately
    hSetBuffering stdout NoBuffering >>
    putStrLn "=================================" >>
    putStrLn "      SaveLah : Budget App       " >>
    putStrLn "=================================">>

    putStr "Enter your username to login: " >>
   getLine >>= \rawName ->
    let username = trim rawName in -- remove accidental spaces
    
    if null username 
        then main -- restart if empty name
        else doesUserExist username >>= \userExists ->

            if userExists
                then loadBudget username >>= \initialBudget ->
                     loadDebts username  >>= \initialDebts ->
                     loadLimit username  >>= \initialLimit ->
                     putStrLn ("\nWelcome back, " ++ username ++ "!") >>
                     menuLoop username initialBudget initialDebts initialLimit
                else putStrLn ("\nWelcome, " ++ username ++ "! Creating new account...") >>
                     askForLimitLoop >>= \limit ->
                     saveLimit username limit >>
                     menuLoop username mempty mempty limit

-- ==========================================
-- MENU LOOP
-- ==========================================
-- Menu loop with updated budget
menuLoop :: String -> Budget -> DebtList -> Double -> IO ()
menuLoop username budget debts limit = do
    -- 1. Get Real Date
    now <- getCurrentTime
    timezone <- getCurrentTimeZone
    let (year, month, _) = toGregorian $ localDay $ utcToLocalTime timezone now
    let currentMonthStr = printf "%02d-%d" month year :: String

    -- 2. Calculate Remaining using the CURRENT MONTH string
    let remaining = calculateRemaining budget limit currentMonthStr

    putStrLn $ "\n--- User: " ++ username ++ " ---"
    printf "Budget Status: RM %.2f Left (Limit: RM %.2f)\n" remaining limit
    putStrLn "1. Add New Expense"
    putStrLn "2. View All Expenses"
    putStrLn "3. View Spending Analysis"
    putStrLn "4. Edit Expense"
    putStrLn "5. Split Bill Tool"
    putStrLn "6. View/Manage Debt"
    putStrLn "7. Reset Monthly Budget"
    putStrLn "8. Save & Exit"
    putStrLn "================================="
    putStr   "Choose an option: "
    
    choice <- getLine
    
    case choice of
        "1" -> do
            newBudget <- addExpenseUI budget
            menuLoop username newBudget debts limit -- Loop with UPDATED list
            
        "2" -> do
            viewExpensesUI budget
            menuLoop username budget debts limit -- Loop with SAME list
            
        "3" -> do
            viewAnalysisUI budget limit
            menuLoop username budget debts limit

        "4" -> do
            let sortedBudget = sortExpensesByDate budget
            newBudget <- editExpenseUI sortedBudget
            menuLoop username newBudget debts limit

        "5" -> do
            (newBudget, newDebts) <- splitBillUI username budget debts
            menuLoop username newBudget newDebts limit 
            
        "6" -> do
            newDebts <- viewDebtsUI debts
            menuLoop username budget newDebts limit

        "7" -> do
            putStrLn "\n--- Reset Budget ---"
            newLimit <- getPositiveDouble "Enter New Monthly Limit (RM) or 'q' to cancel: "
            if newLimit == -1.0 
                then do
                    putStrLn "Cancelled. Keeping old limit."
                    menuLoop username budget debts limit
                else do
                    saveLimit username newLimit
                    menuLoop username budget debts newLimit

        "8" -> do
            saveBudget username budget
            saveDebts username debts
            putStrLn "All data saved. Goodbye!"
        
        _   -> do
            putStrLn "Invalid option, please try again."
            menuLoop username budget debts limit

-- ==========================================
-- ERROR HANDLING
-- ==========================================
-- Remove accidental space
trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

-- Valid y/n Input
askYesNo :: String -> IO (Maybe Bool)
askYesNo prompt = 
    putStr prompt >>
    getLine >>= \rawInput ->
    let input = trim rawInput in
    case input of
        "y" -> return (Just True)
        "n" -> return (Just False)
        "q" -> return Nothing
        _   -> putStrLn "Invalid input. Please type 'y', 'n' or 'q'." >>
            askYesNo prompt

-- Wrap askYesNo for simple cases where we default to False on 'q'
askYesNoSimple :: String -> IO Bool
askYesNoSimple prompt = do
    res <- askYesNo prompt
    case res of
        Just b  -> return b
        Nothing -> return False

calculateSum :: String -> Maybe Double
calculateSum input = 
    let 
        step1 = (\c -> if c == '+' then ' ' else c) <$> input
        step2 = mconcat $ map (\c -> if c == '-' then " -" else [c]) step1
        parts = words step2
        maybeNumbers = mapM readMaybe parts :: Maybe [Double]
    in getSum . foldMap Sum <$> maybeNumbers

getPositiveDouble :: String -> IO Double
getPositiveDouble prompt = do
    putStr prompt
    rawInput <- getLine
    let input = trim rawInput -- Trim spaces
    if input == "q" then return (-1.0) -- Signal to quit
    else case calculateSum input of
        Just number | number >= 0 -> do
            if any (`elem` "+-") input 
                then printf "   [Total: %.2f]\n" number 
                else return ()
            return number
        _ -> do
            putStrLn "Error: Invalid number. (Type 'q' to cancel)"
            getPositiveDouble prompt

getDateFromUser :: IO String
getDateFromUser = do
    putStr "Enter Date (DD-MM-YYYY) or 'q' to cancel: "
    rawInput <- getLine
    let input = trim rawInput
    if input == "q" then return "q"
    else if isValidDate input
        then return input
        else do
            putStrLn "Error: Format must be DD-MM-YYYY."
            getDateFromUser

validateNonEmpty :: String -> Maybe String
validateNonEmpty s = if null s then Nothing else Just s

validateLength :: String -> Maybe String  
validateLength s = if length s >= 3 then Just s else Nothing

validateInput :: String -> Maybe String
validateInput s = (validateNonEmpty >=> validateLength) s

getNonEmptyString :: String -> IO String
getNonEmptyString prompt = do
    putStr prompt
    rawInput <- getLine
    let input = trim rawInput
    if input == "q" then return "q" -- Quit signal
    else case validateInput input of  -- Using composed validator
        Nothing -> putStrLn "Error: Invalid input." *> getNonEmptyString prompt
        Just valid -> return valid

-- Category Selection
getCategoryFromUser :: IO (Maybe Category)
getCategoryFromUser = do
    putStrLn "Select Category:"
    putStrLn "1. Food"
    putStrLn "2. Grocery"
    putStrLn "3. Transport"
    putStrLn "4. Entertainment"
    putStrLn "5. Study"
    putStrLn "6. Others"
    putStr "Enter Option (or 'q' to cancel): "
    rawInput <- getLine
    let input = trim rawInput
    case input of
        "q" -> return Nothing
        "1" -> return (Just Food)
        "2" -> return (Just Grocery)
        "3" -> return (Just Transport)
        "4" -> return (Just Entertainment)
        "5" -> return (Just Study)
        "6" -> return (Just Others)
        _   -> do { putStrLn "Invalid." *> getCategoryFromUser }

-- Get Inputs Loop
getMultipleInputs :: [(String, Double)] -> IO [(String, Double)]
getMultipleInputs acc = do
    rawName <- getLine
    let name = trim rawName
    if name == "done"
        then if null acc 
             then do { putStrLn "Add at least one person before finishing." *> putStr "Name: " *> getMultipleInputs acc }
             else return (reverse acc)
        else if name == "q"
             then do { putStrLn "Cancelled." *> return [] }
        else if null name 
             then do { putStr "Name cannot be empty. Name (or 'done'): " *> getMultipleInputs acc }
             else do
                amt <- getPositiveDouble ("Amount for " ++ name ++ ": ")
                if amt == -1.0 
                    then do { putStrLn "Input cancelled." *> return [] }
                    else do
                        putStr "Next Name (or 'done'): "
                        getMultipleInputs ((name, amt) : acc)

getFixedNumberNames :: Int -> [String] -> IO [String]
getFixedNumberNames 0 acc = return (reverse acc)
getFixedNumberNames n acc = do
    putStr $ "Enter Name (" ++ show n ++ " remaining) or 'q' to cancel: "
    rawName <- getLine
    let name = trim rawName 

    if name == "q" then return [] 
    else if null name 
        then do { putStrLn "Empty name." *> getFixedNumberNames n acc }
        else getFixedNumberNames (n-1) (name : acc)

-- ==========================================
-- UI TOOLS
-- ==========================================
-- Calculate remaining for the menu header
calculateRemaining :: Budget -> Double -> String -> Double
calculateRemaining budget limit currentMonthStr = 
    let 
        -- Filter: Keep only expenses where "MM-YYYY" matches the current month
        monthlyExpenses = filter (\e -> drop 3 (exDate e) == currentMonthStr) budget
        totalSpent = sum (map exAmount monthlyExpenses)
    in 
        limit - totalSpent

-- Valid Limit Input
askForLimitLoop :: IO Double
askForLimitLoop = do
    val <- getPositiveDouble "Set Monthly Budget Limit (RM): "
    if val == -1.0 
        then do
            putStrLn "Error: You must set a limit to create an account."
            askForLimitLoop
        else return val

-- Add Expenses
addExpenseUI :: Budget -> IO Budget
addExpenseUI budget = do
    putStrLn "\n--- New Expense Entry (Type 'q' to cancel) ---"
    amt  <- getPositiveDouble "Amount (Support + and -): "
    if amt == -1.0 
        then do 
            putStrLn "Cancelled."
            return budget 
        else do
            date <- getDateFromUser
            if date == "q" 
                then do 
                    putStrLn "Cancelled."
                    return budget 
                else do
                    case validateEntry amt date of
                        Left err -> do
                            putStrLn $ "VALIDATION FAILED: " ++ err
                            return budget
                        Right validAmt -> do
                            doSaveInternal validAmt date budget

-- View Expenses
viewExpensesUI :: Budget -> IO ()
viewExpensesUI budget = do
    putStrLn "\n--- View Expenses ---"
    putStrLn "1. Current Month Only"
    putStrLn "2. Show All History"
    putStrLn "3. Back"
    putStr   "Select option : "
    
    choice <- getLine
    let input = trim choice
    
    case choice of
        "1" -> do 
            now <- getCurrentTime
            timezone <- getCurrentTimeZone
            let (year, month, _) = toGregorian $ localDay $ utcToLocalTime timezone now
            let currentMonthStr = printf "%02d-%d" month year :: String
            
            let monthlyExpenses = filter (\e -> drop 3 (exDate e) == currentMonthStr) (sortExpensesByDate budget)
            
            printExpensesTable ("Month: " ++ currentMonthStr) monthlyExpenses
        
        "2" -> do
            -- Option 2: Show EVERYTHING (Sorted)
            printExpensesTable "All History" (sortExpensesByDate budget)

        "3" -> return ()
        "q" -> return ()

        _   -> do 
            putStrLn "Error: Invalid option. Please choose 1, 2, or 3."
            viewExpensesUI budget

-- Print the table cleanly (Avoids repeating code)
printExpensesTable :: String -> Budget -> IO ()
printExpensesTable title expenses = do
    putStrLn $ "\n--- Expenses List (" ++ title ++ ") ---"
    if null expenses
        then putStrLn "No records found."
        else do
            -- Header
            printf "%-12s | %-15s | %-10s | %s\n" "Date" "Category" "Amount" "Description"
            putStrLn "------------------------------------------------------------"
            -- Rows
            mapM_ (\e -> printf "%-12s | %-15s | RM %7.2f | %s\n" 
                    (exDate e) (show (exCategory e)) (exAmount e) (exDescription e)) expenses
            
            -- Footer Total
            putStrLn "------------------------------------------------------------"
            printf "TOTAL: RM %.2f\n" (sum (map exAmount expenses))

    putStrLn "\nPress Enter to continue..." >> void getLine

-- View Analysis incl Budget
viewAnalysisUI :: Budget -> Double -> IO ()
viewAnalysisUI budget limit = do
    -- 1. Get Current Date 
    now <- getCurrentTime
    timezone <- getCurrentTimeZone
    let (year, month, _) = toGregorian $ localDay $ utcToLocalTime timezone now
    let currentMonthStr = printf "%02d-%d" month year :: String

    putStrLn $ "\n--- Spending Report (" ++ currentMonthStr ++ ") ---"
    
    -- 2. Pass the month string to generateReport
    let report = generateReport budget currentMonthStr
    
    if null report 
        then putStrLn "No expenses recorded for this month."
        else mapM_ (\(cat, total) -> printf "%-15s : RM %.2f\n" (show cat) total) report

    -- 3. Calculate Grand Total
    let grandTotal = sum (map snd report)
    putStrLn "-----------------------"
    printf "TOTAL SPENT     : RM %.2f\n" grandTotal
    
    -- 3. Check Budget Health 
    putStrLn "-----------------------"
    putStrLn $ getBudgetStatus grandTotal limit
    putStrLn "-----------------------"

    putStrLn "Press Enter to return..." >> void getLine

-- Edit Expense
editExpenseUI :: Budget -> IO Budget
editExpenseUI budget = do
    putStrLn "\n--- Edit Expense ---"
    if null budget 
        then do { putStrLn "No records to edit."; return budget } 
        else do
            mapM_ (\(i, e) -> printf "%d. [%s] %s - RM %.2f (%s)\n" (i::Int) (show (exCategory e)) (exDate e) (exAmount e) (exDescription e)) (zip [1..] budget)

            putStr "Enter number to edit (or 'q' to cancel): "
            choice <- getLine
            case readMaybe choice of
                Nothing -> return budget
                Just n | n > 0 && n <= length budget -> do
                    let oldExp = budget !! (n-1)
                    putStrLn $ "\nEditing Item: " ++ exDescription oldExp
                    putStrLn "1. Edit Amount"
                    putStrLn "2. Edit Date"
                    putStrLn "3. Edit Description"
                    putStrLn "4. Edit Category"
                    putStrLn "5. Cancel"
                    putStr "Choose field: "
                    
                    field <- getLine
                    updatedBudget <- case field of
                        "1" -> do
                            putStr "Enter New Amount (or Enter to keep): "
                            amtStr <- getLine
                            newAmt <- if null amtStr 
                                        then return (exAmount oldExp) 
                                        else case calculateSum amtStr of
                                            Just val -> return val
                                            Nothing -> do { putStrLn "Invalid number. Keeping old."; return (exAmount oldExp) }
                            
                            let newExp = oldExp { exAmount = newAmt }
                            return (replaceAtIndex (n-1) newExp budget)
                        
                        "2" -> do
                            newDate <- getDateFromUser
                            if newDate == "q" 
                                then return budget
                                else do
                                    let newExp = oldExp { exDate = newDate }
                                    return (replaceAtIndex (n-1) newExp budget)

                        "3" -> do
                            newDesc <- getNonEmptyString "Enter New Description: "
                            if newDesc == "q" 
                                then return budget
                                else do
                                    let newExp = oldExp { exDescription = newDesc }
                                    return (replaceAtIndex (n-1) newExp budget)
                        
                        "4" -> do
                            newCatMaybe <- getCategoryFromUser
                            case newCatMaybe of
                                Nothing -> return budget
                                Just newCat -> do
                                    let newExp = oldExp { exCategory = newCat }
                                    return (replaceAtIndex (n-1) newExp budget)

                        _ -> do
                            putStrLn "Edit Cancelled."
                            return budget

                    putStrLn ">>> Item Updated."
                    -- Ask if they want to edit another
                    more <- askYesNoSimple "Edit another expense? (y/n): "
                    if more 
                        then editExpenseUI (sortExpensesByDate updatedBudget)
                        else return (sortExpensesByDate updatedBudget)

                _ -> do
                    putStrLn "Invalid number."
                    return budget

-- Ask to save record (Split Evenly)
askToSave :: Budget -> Double -> String -> IO Budget
askToSave budget amount date = do
    putStr "Save this to your expenses? (y/n): "
    ans <- getLine
    if ans == "y" 
        then doSaveInternal amount date budget
        else return budget

-- Save to database
doSaveInternal :: Double -> String -> Budget -> IO Budget
doSaveInternal amount date budget = do
    desc <- getNonEmptyString "Description: "
    if desc == "q" 
        then return budget 
        else do
            maybeCat  <- getCategoryFromUser
            case maybeCat of
                Nothing -> return budget
                Just cat -> return (Expense amount cat date desc : budget)

-- ==========================================
-- SPLIT BILL
-- ==========================================
-- Ask taxes that supports 'q'
askTaxesSafe :: IO (Maybe (Bool, Bool))
askTaxesSafe = do
    sstM <- askYesNo "Include 6% SST? (y/n) "
    case sstM of
        Nothing -> return Nothing
        Just sst -> do
            svcM <- askYesNo "Include 10% Service? (y/n) "
            case svcM of
                Nothing -> return Nothing
                Just svc -> return (Just (sst, svc))

-- Split Bill UI (Version 3)
splitBillUI :: String -> Budget -> DebtList -> IO (Budget, DebtList)
splitBillUI username budget debts = do
    putStrLn "\n--- Split Bill Calculator ---"
    putStrLn "1. Split Evenly"
    putStrLn "2. Split Separately"
    putStrLn "3. Back"
    putStr   "Choose Mode: "
    choice <- getLine
    case choice of
        "1" -> splitEvenlyUI budget debts 
        "2" -> splitSeparatelyUI username budget debts
        _   -> return (budget, debts)

splitEvenlyUI :: Budget -> DebtList -> IO (Budget, DebtList)
splitEvenlyUI budget debts = do
    amount <- getPositiveDouble "Total Amount (Support + and -) or 'q' to cancel: "
    if amount == -1.0 
        then return (budget, debts) 
        else do
            putStr "Total Number of people including you (or 'q'): "
            pplStr <- getLine

            -- Check for 'q' here
            if trim pplStr == "q" 
                then do 
                    putStrLn "Cancelled."
                    return (budget, debts) 
                else do
                    let people = readMaybe pplStr :: Maybe Int
                    case people of
                        Nothing -> do { putStrLn "Invalid number."; return (budget, debts) }
                        Just p -> do
                            proceed <- if p <= 1 
                                then askYesNoSimple "Splitting with 1 person means you pay full. Continue? (y/n): "
                                else return True
                            
                            if not proceed then splitEvenlyUI budget debts else do
                                
                                taxRes <- askTaxesSafe
                                case taxRes of
                                    Nothing -> do { putStrLn "Cancelled."; return (budget, debts) }
                                    Just (sst, svc) -> do
                                        let share = splitEvenly amount p sst svc
                                        printf ">>> Each person pays: RM %.2f\n" share
                                        
                                        putStrLn "\n--- Saving Records ---"
                                        txnDate <- getDateFromUser
                                        if txnDate == "q" 
                                            then return (budget, debts) 
                                            else do
                                                newBudget <- askToSave budget share txnDate
                                                
                                                let debtorsCount = p - 1
                                                if debtorsCount > 0 
                                                    then do
                                                        putStrLn "--------------------------------"
                                                        recDebtsM <- askYesNo $ "Record debts for other " ++ show debtorsCount ++ " people? (y/n): "
                                                        
                                                        case recDebtsM of
                                                            Nothing -> return (newBudget, debts) -- Cancelled debt recording
                                                            Just False -> return (newBudget, debts)
                                                            Just True -> do
                                                                putStrLn "Enter names:"
                                                                names <- getFixedNumberNames debtorsCount mempty
                                                                if null names 
                                                                    then do { putStrLn "Cancelled."; return (newBudget, debts) } 
                                                                    else do
                                                                        let newDebtItems = map (\n -> Debt n share txnDate) names
                                                                        printf "Recorded %d debts.\n" (length names)
                                                                        return (newBudget, consolidateDebts (debts <> newDebtItems))
                                                    else return (newBudget, debts)

splitSeparatelyUI :: String -> Budget -> DebtList -> IO (Budget, DebtList)
splitSeparatelyUI username budget debts = do
    printf "Enter amount for YOU (%s)\n" username
    uAmt <- getPositiveDouble ""
    if uAmt == -1.0 
        then return (budget, debts) 
        else do
            putStr "Enter names of others (type 'done' when finished or 'q' to cancel):\nName: "
            others <- getMultipleInputs mempty
            
            if null others
                then do { putStrLn "Cancelled."; return (budget, debts) }
                else do
                    taxRes <- askTaxesSafe
                    case taxRes of
                        Nothing -> do { putStrLn "Cancelled."; return (budget, debts) }
                        Just (sst, svc) -> do
                            let myShare = calculateIndividualShare uAmt sst svc
                            let oShares = calculateGroupSplit others sst svc
                            
                            putStrLn "\n--- Calculated Shares ---"
                            printf "%-10s : RM %.2f (YOU)\n" username myShare
                            mapM_ (\(n, a) -> printf "%-10s : RM %.2f\n" n a) oShares
                            
                            putStrLn "\n--- Saving Records ---"
                            txnDate <- getDateFromUser
                            if txnDate == "q" 
                                then return (budget, debts) 
                                else do
                                    newB <- askToSave budget myShare txnDate

                                    saveDebtsM <- askYesNo "Save others' debts? (y/n): "

                                    newD <- case saveDebtsM of
                                            Just True -> do
                                                let newDebtItems = map (\(n, a) -> Debt n a txnDate) oShares
                                                putStrLn "Debts recorded!"
                                                return (consolidateDebts (debts ++ newDebtItems))
                                            _ -> return debts
                                    return (newB, newD)

-- ==========================================
-- DEBT MANAGEMENT
-- ==========================================     
-- View Debt
viewDebtsUI :: DebtList -> IO DebtList
viewDebtsUI [] = do { putStrLn "\nNo outstanding debts."; return [] }
viewDebtsUI debts = do
    putStrLn "\n--- Debt Tracker (Who owes you) ---"
    mapM_ (\(i, d) -> printf "%d. %s owes RM %.2f (from %s)\n" (i::Int) (dName d) (dAmount d) (dDate d)) (zip [1..] debts)
    
    putStr "\nEnter number to clear (0 to BACK): "
    sel <- getLine
    case readMaybe sel of
        Just 0 -> return debts -- Exit loop
        Just n | n > 0 && n <= length debts -> do
            let (before, after) = splitAt (n-1) debts
            let newDebts = before ++ drop 1 after
            putStrLn ">>> Cleared successfully!"
            viewDebtsUI newDebts
        _ -> do
            putStrLn "Invalid number."
            viewDebtsUI debts --Try Again
