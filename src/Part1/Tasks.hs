module Part1.Tasks where

import Data.List (sort)

mySin :: Double -> Double
mySin = taylor 1

myCos :: Double -> Double
myCos = taylor 0

taylor :: Integer -> Double -> Double
taylor power x
    | isNaN x || isInfinite x = 0 / 0
    | otherwise = sum (scanl next first [power+1, power+3 .. power+39])
    where
        y = x - fromInteger (round (x / (2*pi))) * (2*pi)
        first = if power == 0 then 1 else y
        next term n = -term * y * y / fromIntegral (n * (n+1))

myGCD :: Integer -> Integer -> Integer
myGCD a 0 = abs a
myGCD a b = myGCD b (a `mod` b)

isDateCorrect :: Integer -> Integer -> Integer -> Bool
isDateCorrect day month year =
    month >= 1 && month <= 12 && day >= 1 && day <= days
    where
        leap = year `mod` 400 == 0 || (year `mod` 4 == 0 && year `mod` 100 /= 0)
        days | month == 2 = if leap then 29 else 28
             | month `elem` [4,6,9,11] = 30
             | otherwise = 31

myPow :: Integer -> Integer -> Integer
myPow x n
    | n < 0 = error "myPow: negative exponent"
    | n == 0 = 1
    | even n = half * half
    | otherwise = x * myPow x (n-1)
    where half = myPow x (n `div` 2)

isPrime :: Integer -> Bool
isPrime n = n >= 2 && all (\d -> n `mod` d /= 0) divisors
    where divisors = takeWhile (\d -> d*d <= n) [2..]

type Point2D = (Double, Double)

shapeArea :: [Point2D] -> Double
shapeArea [] = 0
shapeArea points@(first:rest) = abs (sum (zipWith cross points (rest ++ [first]))) / 2
    where cross (x,y) (u,v) = x*v - y*u

triangleKind :: Double -> Double -> Double -> Integer
triangleKind a b c
    | any (\v -> isNaN v || isInfinite v) [a,b,c] = -1
    | x <= 0 || x + y <= z = -1
    | abs difference <= 1e-12 = 2
    | difference > 0 = 1
    | otherwise = 0
    where
        [x,y,z] = sort [a,b,c]
        difference = (x/z)*(x/z) + (y/z)*(y/z) - 1
