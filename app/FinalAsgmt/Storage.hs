module Storage where

import System.IO

import System.Directory (doesFileExist) 
import Control.Exception (catch, IOException) 
import Types

-- Define the filename we will use
fileName :: FilePath
fileName = "budget_data.txt"

-- Save Budget to Text File 
saveBudget :: Budget -> IO ()
saveBudget budget = do
    putStrLn "Saving data..."
    writeFile fileName (show budget)
    putStrLn "Data saved successfully."

-- Load Budget
loadBudget :: IO Budget
loadBudget = do
    exists <- doesFileExist fileName
    if exists
        then do
            contents <- readFile fileName
            let budget = read contents :: Budget
            putStrLn "Data loaded successfully."
            return budget
        else do
            putStrLn "No previous data found. Starting with empty budget."
            return []