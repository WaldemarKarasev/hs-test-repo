module Part5.Tasks where

import Util(notImplementedYet)

-- Реализуйте левую свёртку
myFoldl :: (b -> a -> b) -> b -> [a] -> b
myFoldl f acc [] = acc
myFoldl f acc (x:xs) = myFoldl f (f acc x) xs

-- Реализуйте правую свёртку
myFoldr :: (a -> b -> b) -> b -> [a] -> b
myFoldr f acc [] = acc
myFoldr f acc (x:xs) = f x (myFoldr f acc xs)

-- Используя реализации свёрток выше, реализуйте все остальные функции в данном файле

myMap :: (a -> b) -> [a] -> [b]
myMap f [] = []
myMap f list = myFoldr (\y ys -> f y : ys) [] list
-- myMap f list = myFoldl (\y ys -> f y : ys) [] list

myConcatMap :: (a -> [b]) -> [a] -> [b]
myConcatMap f = myFoldr ((++) . f) []

myConcat :: [[a]] -> [a]
myConcat = myFoldl (++) []

myReverse :: [a] -> [a]
myReverse = myFoldl (\ys y -> y : ys) []

-- filterM x xs p = if p then x : xs else xs  
myFilter :: (a -> Bool) -> [a] -> [a]
myFilter p = myFoldr (\y ys -> if p y then y : ys else ys) []

myPartition :: (a -> Bool) -> [a] -> ([a], [a])
myPartition p = myFoldr (\y (listT, listF) -> if p y then (y : listT, listF) else (listT, y : listF)) ([],[])