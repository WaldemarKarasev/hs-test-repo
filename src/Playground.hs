module Main where

import Part1.Tasks

main :: IO ()
-- main = print pi
main = do
    print . myGCD 0 $ 1
    print . myGCD 60 $ 90
    print . myGCD 12 $ 60
    print . myGCD 123 $ 145
