module Logic where
import Types
import Text.Printf

-- Split Bill Calculator
calculateSplit :: Double -> [String] -> [(String, Double)]
calculateSplit totalAmount names = 
    let 
        numberOfPeople = fromIntegral (length names)
        sharePerPerson = totalAmount / numberOfPeople
    in 
        [(name, sharePerPerson) | name <- names]

-- Filters the budget list by a specific category and sums the amounts.
totalByCategory :: Category -> Budget -> Double
totalByCategory targetCat budget = 
    sum [exAmount x | x <- budget, exCategory x == targetCat]