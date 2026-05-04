

{-
Program Name: Assignment08.hs

Collaborators: N/A
External Sources: {
    -chatGPT only for figuring out IO Char issues
}
Author: Logan Whitt
KU ID: 3152587
Creation Date: 04/29/26 -- 04/XX/26



-}
import System.IO
import Data.Char (ord, chr)

type Board = [Int]
initial :: Board
initial = [5,4,3,2,1]

endBoard :: [Int]
endBoard = [0,0,0,0,0]

playerTurn :: Int
playerTurn = 1      --start at player 1
-- 2 for player 2 (technically anything else)
 



-- 1 - for player 1
-- Anything else is player 2

nim :: IO ()
nim = play initial 1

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

play :: Board -> Int -> IO()
play board player = do
    putChar '\n'
    displayBoard board 1
    if isGameOver board
        then do
            putStrLn "Game over!"
            let winning_str = getCurrentPlayerString (player - 1) ++ " wins!"
            --this works because given player is NOT WINNER
            --other player is
            --therefore, because player 2's number is 2; 2-1 will be 1
            --and if player 1 is up, then 1-1 will be 0, which will trigger the else and give Player 2
            putStrLn winning_str
            return ()
    else
        do
            let player_turn_str = getCurrentPlayerString player ++ " Up"
            putStrLn player_turn_str
            rowChar <- getRowNumber board   --get rid of IO function part of IO Char
            let row = convertCharToNum rowChar  --convert Char to Int
            --repeat
            starsChar <- getStarNumber board row

            let stars = convertCharToNum starsChar

            let new_board = removeStarsFromBoardAtRow board row stars 1     --iterate through entire board

            if player == 1
                then
                    play new_board 2
            else
                play new_board 1
        




getCurrentPlayerString :: Int -> String
getCurrentPlayerString player = 
    if player == 1
        then "Player 1"
    else
        "Player 2"


displayBoard :: Board -> Int -> IO()
displayBoard [] _ = do
    putChar '\n'    --for formatting
    return ()     --end recursion; board is printed
displayBoard (x:xs) row = do

    let 
        row_char = convertNumToChar row
        row_str = row_char : ": " -- colon because row_char is a char, not string

    putStr row_str   --put out row number (EX: "1: ")

    --putStrLn $ concat $ (replicate x) "* "  --
    let number_of_stars = concat $ (replicate x) "* "   --get number of stars
    putStrLn number_of_stars
    --found from here: https://stackoverflow.com/questions/27152721/haskell-replicate-elements-in-a-list
    displayBoard xs (row+1) -- continue recursion

isGameOver :: Board -> Bool
isGameOver board = and $ map (==0) board    
 --if ALL elements are 0, it's game over -- TRUE
    --Else, False


getRowNumber :: Board -> IO Char
getRowNumber board = do
    putStrLn "Enter row number"
    rowNumC <- getChar
    if isValidNumber rowNumC && isRowIsEmpty board rowNumC
        then do
            --putStrLn "\nValid row number!"
            putChar '\n'
            return rowNumC
    else
        do
            putStrLn "\nInvalid row number!"
            putStrLn "Try again!"
            getRowNumber board
            
    
getStarNumber :: Board -> Int -> IO Char
-- we know row is valid so don't need to check if row is empty
-- WE DO still need row index to check if given amount of stars is Greater Than stars in row
getStarNumber board rowNum = do
    putStrLn "Stars to remove:"
    starNumC <- getChar
    if isValidNumber starNumC && not (isGivenStarsGreaterThanStarsInRow board rowNum starNumC)
        then do
            --putStrLn "\nValid stars number!"
            putChar '\n'
            return starNumC
    else 
        do
            putStrLn "\nInvalid stars number!"
            putStrLn "Try again!"
            getStarNumber board rowNum


isGivenStarsGreaterThanStarsInRow :: Board -> Int -> Char -> Bool
isGivenStarsGreaterThanStarsInRow board rowNum starNumC = 
    let stars = convertCharToNum starNumC   
        index = rowNum - 1  -- index minus 1 because (1-5) and 0 based index
    in (board !! (index)) < stars


isValidNumber :: Char -> Bool
--works for both stars AND rows
isValidNumber c = c `elem` ['1'..'5']

isRowIsEmpty :: Board -> Char -> Bool
isRowIsEmpty board c = 
    let index = convertCharToNum c - 1
    in (board !! index) /= 0

{-
Get player moves
Have a function that calls a helper
If the helper actually gets the input from the user
the base function checks it and calls the helper again if invalid
-}

removeStarsFromBoardAtRow :: Board -> Int -> Int -> Int -> Board
--Iterate through the list
-- if row matches the row we're at,
    --decrement star count by given amount
--else, continue iteration
removeStarsFromBoardAtRow [] _ _ _ = [] -- end recursion
removeStarsFromBoardAtRow (current_star_count : remaining_board) row stars_to_remove current_row
    | current_row == row        = (current_star_count - stars_to_remove) : removeStarsFromBoardAtRow remaining_board row stars_to_remove (current_row + 1)
    | otherwise                 = current_star_count : removeStarsFromBoardAtRow remaining_board row stars_to_remove (current_row + 1)


convertCharToNum :: Char -> Int
convertCharToNum '1'    = 1
convertCharToNum '2'    = 2
convertCharToNum '3'    = 3
convertCharToNum '4'    = 4
convertCharToNum '5'    = 5
convertCharToNum  _     = error "Invalid input given on conversion of Char to Num"


convertNumToChar :: Int -> Char
convertNumToChar i
    | i >= 0 && i <= 9    = (chr (i+48))
    | otherwise             = error "Invalid int given on conversion "