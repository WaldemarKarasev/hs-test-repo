module Part1.Tasks where

import Util(notImplementedYet)
import GHC.Real (fromIntegral)
import Data.List (sort)

factorial :: Int -> Integer
factorial 0 = 1
factorial n = fromIntegral n * factorial (n - 1) 

-- [-pi, pi]
piNormilize :: Double -> Double
piNormilize x = x - twoPi * fromIntegral (floor (x / twoPi) :: Integer)
    where
        twoPi = 2 * pi

taylorSin :: Double -> Int -> Double
taylorSin x 0 = x
taylorSin x n = sign * divident / divisor + taylorSin x (n-1) 
    where
        sign = if even n then 1 else -1 
        divident = x ^ fromIntegral (2 * n + 1)
        divisor = fromIntegral . factorial $ (2 * n + 1)

taylorCos :: Double -> Int -> Double
taylorCos x 0 = 1
taylorCos x n = sign * divident / divisor + taylorCos x (n-1) 
    where
        sign = if even n then 1.0 else -1.0 
        divident = x ^ fromIntegral (2 * n)
        divisor = fromIntegral . factorial $ (2 * n)


-- синус числа (формула Тейлора)
mySin :: Double -> Double
mySin x = taylorSin x' 10
  where
    x' = piNormilize x
    
-- косинус числа (формула Тейлора)
myCos :: Double -> Double
myCos x = taylorCos x' 10
  where
    twoPi = 2 * pi
    y     = x - twoPi * fromIntegral (floor (x / twoPi) :: Integer) -- [0, 2pi)
    -- [-pi, pi] 
    x' | y >  pi   = y - twoPi
        | y < -pi   = y + twoPi
        | otherwise = y
    -- x' = piNormilize x


-- наибольший общий делитель двух чисел
myGCD :: Integer -> Integer -> Integer
myGCD a b = 
    if a == 0 
        then abs b 
        else myGCD (b `mod` a) a
    

-- является ли дата корректной с учётом количества дней в месяце и
-- вискокосных годов? 
-- day -> month -> year
isDateCorrect :: Integer -> Integer -> Integer -> Bool
isDateCorrect day month year 
    | day <= dayInMonth && day > 0 = True 
    | otherwise = False
    where
        -- isLeap = (year `mod` 4 == 0 && year `mod` 100 /= 0) 
        --     && ((year `mod` 4 == 0) && (year `mod` 100 /= 0) && (year `mod` 400 /= 0))
        isLeap = (year `mod` 400 == 0) || (year `mod` 4 == 0 && year `mod` 100 /= 0)

        dayInMonth =
            case month of 
            1 -> 31 
            2 -> if isLeap then 29 else 28 
            3 -> 31
            4 -> 30
            5 -> 31
            6 -> 30
            7 -> 31
            8 -> 31
            9 -> 30 
            10 -> 31
            11 -> 30
            12 -> 31
            _ -> 0
            
-- возведение числа в степень, duh
-- готовые функции и плавающую арифметику использовать нельзя
myPow :: Integer -> Integer -> Integer
myPow x 0 = 1
myPow x n = x * myPow x (n-1) 

-- является ли данное число простым?
isPrime :: Integer -> Bool
isPrime n 
    | n < 2 = False 
    | otherwise  = null [d | d <- [2..limit], n `mod` d == 0]
    where
        limit = floor . sqrt $ fromInteger n 

type Point2D = (Double, Double)

-- рассчитайте площадь многоугольника по формуле Гаусса
-- многоугольник задан списком координат
shapeArea :: [Point2D] -> Double
shapeArea points 
    | length points < 3 = 0.0
    | otherwise = 0.5 * abs (sum crossProduct)
    where
        shiftedPoints = tail points ++ [head points]
        bootstrapPairsList = zip points shiftedPoints
        crossProduct = [x1 * y2 - x2 * y1 | ((x1, y1), (x2, y2)) <- bootstrapPairsList]


-- треугольник задан длиной трёх своих сторон.
-- функция должна вернуть
--  0, если он тупоугольный
--  1, если он остроугольный
--  2, если он прямоугольный
--  -1, если это не треугольник
triangleKind :: Double -> Double -> Double -> Integer
triangleKind l1 l2 l3
    | not isTriangle = -1 
    | max^2 > a^2 + b^2 = 0
    | max^2 < a^2 + b^2 = 1
    | otherwise  = 2
    where
        isTriangle = l1 + l2 > l3 && l1 + l3 > l2 && l2 + l3 > l1
        [a, b, max] = sort [l1, l2, l3]
        -- (a, b, max) = split3 l1 l2 l3

-- split3 :: Double -> Double -> Double -> (Double, Double, Double)
-- split3 a b c 
--     | a >= b && a >= c = (b, c, a)
--     | b >= a && b >= c = (a, c, b)
--     | otherwise = (a, b, c)