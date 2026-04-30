

{-
Program Name: Assignment08.hs

Collaborators: N/A
External Sources: {
    -chatGPT for parseNegativeNumbers, shunt, popOperators, and error checking help
}
Author: Logan Whitt
KU ID: 3152587
Creation Date: 04/29/26 -- 04/XX/26


-}
import System.IO
import Data.Char (ord)

type Board = [Int]
initial :: Board
initial = [5,4,3,2,1]

playerTurn :: Int
playerTurn = 1      --start at player 1

 



-- 1 - for player 1
-- Anything else is player 2

--nim :: IO ()
--nim = play initial 1

--play :: Board -> Int -> IO()
{-
    STEPS
    1) Display Board
    2) Check if game is finished
        -IF SO
        -Display other player as winner
        -END
    3) Prompt current player to make a move
        -Player
            -followed by player number
            -EX: "Player 1" or "Player 2"
        - "Row number:"
        - "Stars to remove:"
        -If valid move, update board
            -ELSE
            -ask for move again and display error message
-}
--play b i = displayBoard b


displayBoard :: Board -> IO()
displayBoard [] = return ()     --end recursion; board is printed
displayBoard (x:xs) = do
    putStrLn $ concat $ (replicate x) "* "  --print the number of stars
    --found from here: https://stackoverflow.com/questions/27152721/haskell-replicate-elements-in-a-list
    displayBoard xs -- continue recursion

isGameOver :: Board -> Bool
isGameOver board = and $ map (==0) board    
 --if ALL elements are 0, it's game over -- TRUE
    --Else, False


getRowNumber :: Board -> IO ()
getRowNumber board = do
    putStrLn "Enter row number"
    c <- getChar
    if checkIfValidRowNumber c && checkIfValidRowNumber c
        then do
            putStrLn "\nValid move!"
            --move = (convertCharToNum c, 0)
    else
        do
            putStrLn "Invalid move!"
            getRowNumber board
            
    


checkIfValidRowNumber :: Char -> Bool
checkIfValidRowNumber c = c `elem` ['1'..'5']

{-
Get player moves
Have a function that calls a helper
If the helper actually gets the input from the user
the base function checks it and calls the helper again if invalid
-}



convertCharToNum :: Char -> Int
convertCharToNum '1'    = 1
convertCharToNum '2'    = 2
convertCharToNum '3'    = 3
convertCharToNum '4'    = 4
convertCharToNum '5'    = 5
convertCharToNum  _     = -1