module Part6.Tests where

import qualified Data.Map

import Test.Tasty.HUnit
import Test.Tasty.QuickCheck
import Part6.Tasks

unit_eye = do
    eye 1 @?= one
    eye 1 @?= [[one]]
    eye 1 @?= SparseMatrix 1 1 (Data.Map.fromList [((0, 0), one)])
    eye 2 @?= [[one, 0], [0, one]]
    eye 2 @?= SparseMatrix 2 2 (Data.Map.fromList [((0, 0), one), ((1, 1), one)])

    where one :: Int; one = 1

unit_zero = do
    zero 1 1 @?= zz
    zero 2 1 @?= [[zz], [zz]]
    zero 1 2 @?= [[zz, zz]]
    zero 2 2 @?= [[zz, zz], [zz, zz]]
    zero 5 5 @?= SparseMatrix 5 5 (Data.Map.fromList ([]::[((Int, Int), Int)]))
    where zz :: Int; zz = 0

unit_get = do
    let mat_1x1 = 1 :: Int
    get mat_1x1 (0, 0) @?= 1

    let mat_2x2 = [[1, 2], [3, 4]] :: [[Int]]
    get mat_2x2 (0, 0) @?= 1
    get mat_2x2 (0, 1) @?= 2
    get mat_2x2 (1, 0) @?= 3
    get mat_2x2 (1, 1) @?= 4

    let sparseMat_2x2 = sparseFromList2D [[1, 0], [0, 2]] 
    get sparseMat_2x2 (0, 0) @?= 1
    get sparseMat_2x2 (0, 1) @?= 0
    get sparseMat_2x2 (1, 0) @?= 0
    get sparseMat_2x2 (1, 1) @?= 2

unit_build = do
    let mat_1x1 = build 0 0 [((0, 0), 1)] :: Int
    mat_1x1 @?= 1

    let mat_2x2 = build 2 2 [((0, 0), 1), ((0, 1), 2), ((1, 0), 3), ((1, 1), 4)] :: [[Int]]
    get mat_2x2 (0, 0) @?= 1
    get mat_2x2 (0, 1) @?= 2
    get mat_2x2 (1, 0) @?= 3
    get mat_2x2 (1, 1) @?= 4

    let sparseMat_2x2 = build 2 2 [((0, 0), 1), ((1, 1), 2)] :: SparseMatrix Int
    get sparseMat_2x2 (0, 0) @?= 1
    get sparseMat_2x2 (0, 1) @?= 0
    get sparseMat_2x2 (1, 0) @?= 0
    get sparseMat_2x2 (1, 1) @?= 2

unit_multiplyMatrix = do
    multiplyMatrix (2 :: Int) (3 :: Int) @?= 6

    let a = [[1, 2], [3, 4]] :: [[Int]]
    let b = [[5, 6], [7, 8]] :: [[Int]]
    multiplyMatrix a b @?= [[19, 22], [43, 50]]

    let sparseA = sparseFromList2D [[1, 2], [3, 4]]
    let sparseB = sparseFromList2D [[5, 6], [7, 8]] :: SparseMatrix Int
    let result = multiplyMatrix sparseA sparseB
    get result (0, 0) @?= 19
    get result (0, 1) @?= 22
    get result (1, 0) @?= 43
    get result (1, 1) @?= 50

unit_determinant = do
    determinant (5 :: Int) @?= 5
    determinant (0 :: Int) @?= 0
    determinant ((-3) :: Int) @?= -3

    determinant ([[7]] :: [[Int]]) @?= 7

    determinant ([[1, 2], [3, 4]] :: [[Int]]) @?= -2
    determinant ([[5, 6], [7, 8]] :: [[Int]]) @?= -2

    determinant ([[2, 5, 3], [1, -2, -1], [1, 3, 4]] :: [[Int]]) @?= -20

    determinant (eye 1 :: [[Int]]) @?= 1
    determinant (eye 2 :: [[Int]]) @?= 1
    determinant (eye 3 :: [[Int]]) @?= 1

    determinant (zero 2 2 :: [[Int]]) @?= 0
    determinant (zero 3 3 :: [[Int]]) @?= 0

    let sparse2x2 = sparseFromList2D [[1, 2], [3, 4]]
    determinant sparse2x2 @?= -2

    let sparse3x3 = sparseFromList2D [[2, 5, 3], [1, -2, -1], [1, 3, 4]]
    determinant sparse3x3 @?= -20

    determinant (eye 2 :: SparseMatrix Int) @?= 1

    determinant (zero 3 3 :: SparseMatrix Int) @?= 0

    let diagSparse = sparseFromList2D [[2, 0, 0], [0, 3, 0], [0, 0, 4]]
    determinant diagSparse @?= 24