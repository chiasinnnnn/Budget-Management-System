module Storage where

import System.IO
import System.Directory (doesFileExist) 

import Types

-- Create file name based on username
getFileName :: String -> String
getFileName username = username ++ "_budget.txt"

-- Limit File Name
getLimitFileName :: String -> String
getLimitFileName username = username ++ "_limit.txt"

-- Save Budget to Text File 
saveBudget :: String -> Budget -> IO ()
saveBudget username budget = do
    let file = getFileName username
    writeFile file (show budget)
    putStrLn "Data saved successfully."

-- Load Budget
loadBudget :: String -> IO Budget
loadBudget username = do
    let file = getFileName username
    exists <- doesFileExist file
    if exists
        then do
            contents <- readFile file
            return (read contents :: Budget)
        else return []

-- Save Limit 
saveLimit :: String -> Double -> IO ()
saveLimit username limit = do
    let file = getLimitFileName username
    writeFile file (show limit)
    putStrLn $ "Monthly limit set to RM " ++ show limit

-- Load Limit
loadLimit :: String -> IO Double
loadLimit username = do
    let file = getLimitFileName username
    exists <- doesFileExist file
    if exists
        then do
            contents <- readFile file
            return (read contents :: Double)
        else return 0.0 -- Default to 0 if no limit set

-- Check if User Exists
doesUserExist :: String -> IO Bool
doesUserExist username = do
    let file = getFileName username
    doesFileExist file

-- Debt File Name
getDebtFileName :: String -> String
getDebtFileName username = username ++ "_debts.txt"

-- Save Debts
saveDebts :: String -> DebtList -> IO ()
saveDebts username debts = do
    let file = getDebtFileName username
    writeFile file (show debts)
    putStrLn "Debts updated."

-- Load Debts
loadDebts :: String -> IO DebtList
loadDebts username = do
    let file = getDebtFileName username
    exists <- doesFileExist file
    if exists
        then do
            contents <- readFile file
            return (read contents :: DebtList)
        else return []