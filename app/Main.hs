module Main where

import Data.Matrix (Matrix)
import qualified Data.Matrix as M
import Data.Set (Set)
import qualified Data.Set as S
import Text.Read (readMaybe)

import Data.Vector (toList)
import Data.Maybe (isJust, listToMaybe, catMaybes)
import Data.Ord (comparing)
import Data.List (minimumBy)

type Sudoku = Matrix (Set Int)

m1 :: [String]
m1 = [ ". 9 3 4 2 7 5 . ."
     , ". . 7 . 1 5 3 . ."
     , ". 2 4 6 8 . . . ."
     , "3 . . 7 6 . 2 1 9"
     , "6 . . . . . . . ."
     , ". . . 1 3 . . . ."
     , "4 . 5 8 . . 9 2 6"
     , ". . 1 2 . 6 . 7 3"
     , ". 7 . . . 9 8 . ." ]

m2 :: [String]
m2 = [ ". . . 4 . . . 8 ."
     , "7 . . . . . . . 4"
     , ". . 3 . 9 2 . 1 ."
     , ". . . . . 7 . . ."
     , "5 . 1 9 8 . . . 7"
     , "8 3 . 5 6 . . . ."
     , ". 7 . . . . 2 . ."
     , "9 . . 8 2 . . . 3"
     , ". . . . . . . 5 ." ]

newSet :: Set Int
newSet = S.fromList [1..9]

prepereCell :: Maybe Int -> Set Int
prepereCell Nothing = newSet
prepereCell (Just n) = S.singleton n

makeSudoku :: [String] -> Sudoku
makeSudoku s = fmap prepereCell (M.fromLists (map readMaybe . words <$> s))

lift :: Set a -> a
lift = S.elemAt 0

get3x3Fragment :: Int -> Int -> Sudoku -> [Set Int]
get3x3Fragment row col m = [m M.! (i, j) | i <- [x..x+2], j <- [y..y+2]]
  where x = ((row-1) `div` 3) * 3 + 1
        y = ((col-1) `div` 3) * 3 + 1

getExclutionSet :: Int -> Int -> Sudoku -> Set Int
getExclutionSet row col =
    S.unions
    . filter ((== 1) . S.size)
    . (get3x3Fragment row col
       <> toList . M.getRow row
       <> toList . M.getCol col)

nakedSingle :: Sudoku -> (Int, Int) -> Set Int -> Set Int
nakedSingle m (row, col) s
    | S.size s == 1 = s
    | otherwise =
    let exclSet = getExclutionSet row col m
        newSet = S.difference s exclSet
    in newSet

constraint :: Sudoku -> Sudoku
constraint m = M.mapPos (nakedSingle m) m

constraintUntilStable :: Sudoku -> Sudoku
constraintUntilStable m =
    let newM = constraint m
    in if newM == m
       then m
       else constraintUntilStable newM

isSolved :: Sudoku -> Bool
isSolved = all ((== 1) . S.size) . M.toList

isValid :: Sudoku -> Bool
isValid m = all (not . S.null) (M.toList m)

backtrack :: Sudoku -> Maybe Sudoku
backtrack m =
    let m' = constraintUntilStable m
    in
    if not (isValid m')
        then Nothing
    else if isSolved m'
        then Just m'
    else
        let
            (row, col, s) =
                minimumBy
                    (comparing (\(_, _, set) -> S.size set))
                    [ (i, j, m' M.! (i, j))
                    | i <- [1..9]
                    , j <- [1..9]
                    , S.size (m' M.! (i, j)) > 1
                    ]

            try n = backtrack (M.setElem (S.singleton n) (row, col) m')

        in
            listToMaybe . catMaybes $ map try (S.toList s)

main :: IO ()
main = putStrLn "Hello, Haskell!"
