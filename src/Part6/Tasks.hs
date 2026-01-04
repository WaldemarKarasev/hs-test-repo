{-# LANGUAGE FlexibleInstances #-}
module Part6.Tasks where

import Util (notImplementedYet)
import Data.Map ( findWithDefault, fromList, Map )
import Data.Maybe

-- Разреженное представление матрицы. Все элементы, которых нет в sparseMatrixElements, считаются нулями
data SparseMatrix a = SparseMatrix {
                                sparseMatrixWidth :: Int,
                                sparseMatrixHeight :: Int,
                                sparseMatrixElements :: Map (Int, Int) a
                         } deriving (Show, Eq)

-- Определите класс типов "Матрица" с необходимыми (как вам кажется) операциями,
-- которые нужны, чтобы реализовать функции, представленные ниже
class Matrix mx where
    dims :: mx -> (Int, Int)                            -- in Matrix out (rowCount, colCount)
    get  :: mx -> (Int, Int) -> Int                     -- in Matrix out (row, col)
    build :: Int -> Int -> [((Int, Int), Int)] -> mx    -- in (rowCount, colCount, valuesMap) out Matrix


-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше
instance Matrix Int where
    dims _ = (1, 1)
    get m (0,0) = m
    get m _ = 0
    build _ _ elems = Data.Map.findWithDefault 0 (0, 0) $ Data.Map.fromList elems



instance Matrix [[Int]] where
    dims [] = (0, 0)
    dims (x : xs) = (1 + length xs, length x)

    get m (row, col)
        | col < 0 || col >= colCount = 0
        | row < 0 || row >= rowCount = 0
        | otherwise = (m !! row) !! col
        where
            (rowCount, colCount) = dims m

    build rowCountW colCountH elems =
        [ [ cell row col | col <- [0 .. colCountH - 1]] | row <- [0 .. rowCountW - 1] ]
        where
            mp = Data.Map.fromList elems
            cell x y = Data.Map.findWithDefault 0 (x, y) mp



instance Matrix (SparseMatrix Int) where
    dims m = (sparseMatrixHeight m, sparseMatrixWidth m)
    get (SparseMatrix w h elems) (row, col)
        | row < 0 || row >= h = 0
        | col < 0 || col >= w = 0
        | otherwise  = Data.Map.findWithDefault 0 (row, col) elems

    build rowCount colCount elems =
        SparseMatrix rowCount colCount (Data.Map.fromList (Prelude.filter (\(_,v) -> v /= 0) elems))

-- Реализуйте следующие функции
-- Единичная матрица
eye :: Matrix m => Int -> m
eye w =
    build w w [((i, i), 1) | i <- [0 .. w - 1]]

-- Матрица, заполненная нулями
zero :: Matrix m => Int -> Int -> m
zero w h = build w h []

-- Перемножение матриц
multiplyMatrix :: Matrix m => m -> m -> m
multiplyMatrix a b =
    let (rowsA, colsA) = dims a
        (rowsB, colsB) = dims b
    in
        if colsA /= rowsB
            then error "multiplyMatrix: wrong dimensions"
            else
                build rowsA colsB
                    [
                        ((row, col), s) | row <- [0 .. rowsA - 1], col <- [0 .. colsB - 1]
                        , let s = sum [ get a (row, k) * get b (k, col) | k <- [0 .. colsA - 1]]
                        , s /= 0
                    ]

-- Определитель матрицы
determinant :: Matrix m => m -> Int
determinant m =
  let (w, h) = dims m
  in
    if w /= h
      then error "determinant: matrix is not square"
      else detByMinors m

detByMinors :: Matrix m => m -> Int
detByMinors m =
  case dims m of
    (0, 0) -> 1
    (1, 1) -> get m (0, 0)
    (n, _) ->
      -- Разложение по первой строке y == 0:
      sum [ cofactor x * get m (x, 0) * detByMinors (minor m x 0) | x <- [0 .. n-1] ]
  where
    cofactor x = if even x then 1 else (-1)

-- Минор: матрица без столбца col и строки row
minor :: Matrix m => m -> Int -> Int -> [[Int]]
minor m col row =
  let (w, h) = dims m
  in
    [ [ get m (x, y) | x <- [0 .. w-1], x /= col ] | y <- [0 .. h-1], y /= row ]


-- построение SparseMatrix из двумерного массива
sparseFromList2D :: [[Int]] -> SparseMatrix Int
sparseFromList2D list2D = build w h elems
    where
        h = length list2D
        w = case list2D of
            [] -> 0
            (r:_) -> length r
        
        elems = [ ((row, col), v) | (row, rowValues) <- zip [0 ..] list2D, (col, v) <- zip [0..] rowValues]
