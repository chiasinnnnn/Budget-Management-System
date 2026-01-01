module Storage where

import System.IO
import System.Directory (doesFileExist) 
-- Fixed Resource Busy Error
import Control.Exception (evaluate)
import Text.Read (readMaybe)

import Types

-- ==========================
-- File Name 
-- ==========================
-- Create file name based on username
getFileName :: String -> String
getFileName username = username ++ "_budget.txt"

-- Limit File Name
getLimitFileName :: String -> String
getLimitFileName username = username ++ "_limit.txt"

-- Debt File Name
getDebtFileName :: String -> String
getDebtFileName username = username ++ "_debts.txt"

-- ==========================
-- File Reader
-- ==========================
-- Forces Haskell to read the full file and CLOSE it immediately.
readStrict :: String -> IO String
readStrict filepath = do
    contents <- readFile filepath
    _ <- evaluate (length contents) -- Force evaluation to close the file handle
    return contents

-- ==========================
-- Save and Load Data
-- ==========================
-- Save Budget to Text File 
saveBudget :: String -> Budget -> IO ()
saveBudget username budget = do
    writeFile (getFileName username) (show budget)
    putStrLn "Data saved."

-- Load Budget
loadBudget :: String -> IO Budget
loadBudget username = do
    let file = getFileName username
    exists <- doesFileExist file
    if exists
        then do
            contents <- readStrict file
            case readMaybe contents of
                Just b  -> return b
                Nothing -> return []
        else return []

-- Save Limit 
saveLimit :: String -> Double -> IO ()
saveLimit username limit = do
    writeFile (getLimitFileName username) (show limit)
    putStrLn $ "Monthly limit set to RM " ++ show limit

-- Load Limit
loadLimit :: String -> IO Double
loadLimit username = do
    let file = getLimitFileName username
    exists <- doesFileExist file
    if exists
        then do
            contents <- readStrict file
            case readMaybe contents of
                Just l  -> return l
                Nothing -> return 0.0
        else return 0.0

-- Check if User Exists
doesUserExist :: String -> IO Bool
doesUserExist username = doesFileExist (getFileName username)

-- Save Debts
saveDebts :: String -> DebtList -> IO ()
saveDebts username debts = do
    writeFile (getDebtFileName username) (show debts)
    putStrLn "Debts updated."

-- Load Debts
loadDebts :: String -> IO DebtList
loadDebts username = do
    let file = getDebtFileName username
    exists <- doesFileExist file
    if exists
        then do
            contents <- readStrict file
            case readMaybe contents of
                Just d  -> return d
                Nothing -> return []
        else return []