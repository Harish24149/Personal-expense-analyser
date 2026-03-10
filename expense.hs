import System.IO

type Expense = (String, Float)

addExpense :: [Expense] -> IO [Expense]
addExpense expenses = do
    putStrLn "Enter expense name:"
    name <- getLine
    putStrLn "Enter amount:"
    amountStr <- getLine
    let amount = read amountStr :: Float
    let newExpense = (name, amount)
    putStrLn "Expense added!"
    return (expenses ++ [newExpense])

viewExpenses :: [Expense] -> IO ()
viewExpenses [] = putStrLn "No expenses recorded."
viewExpenses expenses = do
    putStrLn "Your Expenses:"
    mapM_ print expenses

totalExpense :: [Expense] -> IO ()
totalExpense expenses = do
    let total = sum [amount | (_, amount) <- expenses]
    putStrLn ("Total Expense: " ++ show total)

menu :: [Expense] -> IO ()
menu expenses = do
    putStrLn "\n--- Personal Expense Analyzer ---"
    putStrLn "1. Add Expense"
    putStrLn "2. View Expenses"
    putStrLn "3. Total Expense"
    putStrLn "4. Exit"
    choice <- getLine

    case choice of
        "1" -> do
            newExpenses <- addExpense expenses
            menu newExpenses
        "2" -> do
            viewExpenses expenses
            menu expenses
        "3" -> do
            totalExpense expenses
            menu expenses
        "4" -> putStrLn "Goodbye!"
        _   -> do
            putStrLn "Invalid option!"
            menu expenses

main :: IO ()
main = menu []