module Part1.Tasks where

import Data.List (sort)

fac n = if n == 0 then 1 else n * fac (n - 1)

helper acc term num n x =
  if n == 0
    then acc
    else helper (acc + term) next (num + 2) (n - 1) x
  where
    next = -term * x * x / ((num + 1) * (num + 2))

period = 2 * pi

-- синус числа (формула Тейлора)
mySin :: Double -> Double
mySin x = helper 0.0 new 1 50 new
  where
    turns = round (x / period) :: Integer
    new = x - fromInteger turns * period

-- косинус числа (формула Тейлора)
myCos :: Double -> Double
myCos x = helper 0.0 1 0 50 new
  where
    turns = round (x / period) :: Integer
    new = x - fromInteger turns * period

-- наибольший общий делитель двух чисел
myGCD :: Integer -> Integer -> Integer
myGCD a b = if b == 0 then max a (-a) else myGCD b (a `mod` b)

-- является ли дата корректной с учётом количества дней в месяце и
-- вискокосных годов?
isDateCorrect :: Integer -> Integer -> Integer -> Bool
isDateCorrect d m y
  | d < 1 || m < 1 || m > 12 = False
  | m == 2 = d <= (if isLeapYear then 29 else 28)
  | m `elem` [4, 6, 9, 11] = d <= 30
  | otherwise = d <= 31
  where
    isLeapYear =
      y `mod` 400 == 0 || (y `mod` 4 == 0 && y `mod` 100 /= 0)

-- возведение числа в степень, duh
-- готовые функции и плавающую арифметику использовать нельзя
myPow :: Integer -> Integer -> Integer
myPow x pow
  | pow == 0 = 1
  | otherwise = myPow x (pow - 1) * x

-- является ли данное число простым?
isPrime :: Integer -> Bool
isPrime n = n >= 2 && helper 2
  where
    helper x
      | n < x * x = True
      | n `mod` x == 0 = False
      | otherwise = helper (x + 1)

type Point2D = (Double, Double)

-- рассчитайте площадь многоугольника по формуле Гаусса
-- многоугольник задан списком координат
shapeArea :: [Point2D] -> Double
shapeArea [] = 0
shapeArea points@(hd : tl) = abs $ (/ 2) $ sum $ zipWith mul points (tl ++ [hd])
  where
    mul (x1, y1) (x2, y2) = x1 * y2 - x2 * y1

-- треугольник задан длиной трёх своих сторон.
-- функция должна вернуть
--  0, если он тупоугольный
--  1, если он остроугольный
--  2, если он прямоугольный
--  -1, если это не треугольник
triangleKind :: Double -> Double -> Double -> Integer
triangleKind a b c
  | x + y <= z = -1
  | left < right = 0
  | left > right = 1
  | left == right = 2
  where
    [x, y, z] = sort [a, b, c]
    left = x ** 2 + y ** 2
    right = z ** 2
