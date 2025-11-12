module Part1.Tasks where

import Util(notImplementedYet)
import GHC.Real (fromIntegral)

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
isDateCorrect :: Integer -> Integer -> Integer -> Bool
isDateCorrect = notImplementedYet

-- возведение числа в степень, duh
-- готовые функции и плавающую арифметику использовать нельзя
myPow :: Integer -> Integer -> Integer
myPow x 0 = 1
myPow x n = x * myPow x (n-1) 

-- является ли данное число простым?
isPrime :: Integer -> Bool
isPrime = notImplementedYet

type Point2D = (Double, Double)

-- рассчитайте площадь многоугольника по формуле Гаусса
-- многоугольник задан списком координат
shapeArea :: [Point2D] -> Double
--shapeArea points = notImplementedYet
shapeArea = notImplementedYet

-- треугольник задан длиной трёх своих сторон.
-- функция должна вернуть
--  0, если он тупоугольный
--  1, если он остроугольный
--  2, если он прямоугольный
--  -1, если это не треугольник
triangleKind :: Double -> Double -> Double -> Integer
triangleKind a b c = notImplementedYet
