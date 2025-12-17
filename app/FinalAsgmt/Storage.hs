module Storage where

import System.IO
import System.Directory (doesFileExist) 

import Types

-- Create file name based on username
getFileName :: String -> String
getFileName username = username ++ "_budget.txt"

-- Save Budget to Text File 
saveBudget :: String -> Budget -> IO ()
saveBudget username budget = do
    let file = getFileName username
    putStrLn $ "Saving data... to " ++ file ++ "..."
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
            let budget = read contents :: Budget
            putStrLn $ "Welcome back, " ++ username ++ "! Data loaded."
            return budget
        else do
            putStrLn $ "No record found for " ++ username ++ ". Creating new profile."
            return []