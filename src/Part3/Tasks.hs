module Part3.Tasks where

import Util (notImplementedYet)

-- Функция finc принимает на вход функцию f и число n и возвращает список чисел [f(n), f(n + 1), ...]
finc :: (Int -> a) -> Int -> [a]
finc f n = f n : finc f (n + 1)

-- Функция ff принимает на вход функцию f и элемент x и возвращает список [x, f(x), f(f(x)), f(f(f(x))) ...]
ff :: (a -> a) -> a -> [a]
ff f x = x : ff f (f x) 

-- Дан список чисел. Вернуть самую часто встречающуюся *цифру* в этих числах (если таковых несколько -- вернуть любую)
digits :: Int -> [Int]
digits n
  | n < 0     = digits (abs n)
  | n < 10    = [n]
  | otherwise = digits (n `div` 10) ++ [n `mod` 10]

mostFreq :: [Int] -> Int
mostFreq ns = bestDigit
    where 
        allDigits = concatMap digits ns

        freq d = length (filter (== d) allDigits)

        counts = [(d, freq d) | d <- [0..9]]

        pickMax (d1, f1) (d2, f2)
            | f2 > f1   = (d2, f2)
            | otherwise = (d1, f1)

        (bestDigit, _) = foldr pickMax (head counts) (tail counts)

-- Дан список lst. Вернуть список элементов из lst без повторений, порядок может быть произвольным.
uniq :: (Eq a) => [a] -> [a]
uniq [] = []
uniq (x:xs) = 
    let xs' = uniq xs
    in if elem x xs'
        then xs'
        else x:xs'

-- Функция grokBy принимает на вход список Lst и функцию F и каждому возможному
-- значению результата применения F к элементам Lst ставит в соответствие список элементов Lst,
-- приводящих к этому результату. Результат следует представить в виде списка пар.
grokBy :: (Eq k) => (a -> k) -> [a] -> [(k, [a])]
grokBy f []     = []
grokBy f (x:xs) =
  let key   = f x               -- ключ для текущего элемента
      rest  = grokBy f xs       -- рекурсивное заполнение таблицы с ключом/значения
  in 
    insert key x rest          -- вставка новой пары ключ/значение в таблицу
  where
    -- вставка
    insert :: (Eq k) => k -> a -> [(k, [a])] -> [(k, [a])]
    insert key val [] = [(key, [val])]       -- создание нового ключа в таблице
    insert key val ((k, vs):rest)
      | key == k  = (k, val : vs) : rest     -- добавляем в группу по уже сущкствующему ключу
      | otherwise = (k, vs)      : insert key val rest
