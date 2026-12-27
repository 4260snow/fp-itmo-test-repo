module Part1.Tasks where

-- import Util(notImplementedYet)

reduceAngle :: Double -> Double
reduceAngle x = x - fromInteger k * (2 * pi)
  where
    k = round (x / (2 * pi))

taylor :: Double -> Double -> Double -> Double
taylor x n a
  | n >= 16 = a
  | otherwise = a + taylor x (n + 2) next
  where
    next = -a * x * x / ((n + 1) * (n + 2))

-- синус числа (формула Тейлора)
mySin :: Double -> Double
mySin x = taylor t 1 t
  where
    t = reduceAngle x

-- косинус числа (формула Тейлора)
myCos :: Double -> Double
myCos x = taylor (reduceAngle x) 0 1

-- наибольший общий делитель двух чисел
myGCD :: Integer -> Integer -> Integer
myGCD a 0 = abs a
myGCD a b = myGCD b (a `mod` b)

-- является ли дата корректной с учётом количества дней в месяце и
-- вискокосных годов?
isDateCorrect :: Integer -> Integer -> Integer -> Bool
isDateCorrect d m y =
  y > 0 && m >= 1 && m <= 12 && d >= 1 && d <= days
  where
    leap = y `mod` 400 == 0 || (y `mod` 4 == 0 && y `mod` 100 /= 0)
    days
      | m == 2 && leap = 29
      | m == 2 = 28
      | m == 4 || m == 6 || m == 9 || m == 11 = 30
      | otherwise = 31

-- возведение числа в степень, duh
-- готовые функции и плавающую арифметику использовать нельзя
myPow :: Integer -> Integer -> Integer
myPow _ 0 = 1
myPow x n
  | n < 0 = error "Отрицательная степень"
  | otherwise = x * myPow x (n - 1)

-- является ли данное число простым?
isPrime :: Integer -> Bool
isPrime n = n >= 2 && check 2
  where
    check i
      | i * i > n = True
      | n `mod` i == 0 = False
      | otherwise = check (i + 1)

type Point2D = (Double, Double)

-- рассчитайте площадь многоугольника по формуле Гаусса
-- многоугольник задан списком координат
shapeArea :: [Point2D] -> Double
--shapeArea points = notImplementedYet
shapeArea [] = 0
shapeArea (p:ps) = abs (areaSum p ps) / 2
  where
    areaSum a [] = cross a p
    areaSum a (b:xs) = cross a b + areaSum b xs
    cross (x1, y1) (x2, y2) = x1 * y2 - x2 * y1

-- треугольник задан длиной трёх своих сторон.
-- функция должна вернуть
--  0, если он тупоугольный
--  1, если он остроугольный
--  2, если он прямоугольный
--  -1, если это не треугольник
triangleKind :: Double -> Double -> Double -> Integer
triangleKind a b c
  | a > c = triangleKind c b a
  | b > c = triangleKind a c b
  | a <= 0 || b <= 0 || a + b <= c = -1
  | abs (s - c * c) <= 1e-12 * c * c = 2
  | s < c * c = 0
  | otherwise = 1
  where
    s = a * a + b * b
