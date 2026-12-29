{-# LANGUAGE FlexibleInstances #-}
module Part6.Tasks where

-- import Util (notImplementedYet)

import Data.Map (Map)
import qualified Data.Map as Map

-- Разреженное представление матрицы. Все элементы, которых нет в sparseMatrixElements, считаются нулями
data SparseMatrix a = SparseMatrix {
                                sparseMatrixWidth :: Int,
                                sparseMatrixHeight :: Int,
                                sparseMatrixElements :: Map (Int, Int) a
                         } deriving (Show, Eq)

-- Определите класс типов "Матрица" с необходимыми (как вам кажется) операциями,
-- которые нужны, чтобы реализовать функции, представленные ниже
class Matrix mx where
    size :: mx -> (Int, Int)
    cell :: mx -> Int -> Int -> Int
    build :: Int -> Int -> (Int -> Int -> Int) -> mx

-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше
instance Matrix Int where
    size _ = (1, 1)
    cell x 0 0 = x
    cell _ _ _ = error "У числа только одна ячейка"
    build 1 1 f = f 0 0
    build _ _ _ = error "Число представляет только матрицу 1x1"

instance Matrix [[Int]] where
    size [] = (0, 0)
    size rows@(r:rs)
      | all (\row -> length row == w) rs = (w, length rows)
      | otherwise = error "Строки разной длины"
      where w = length r
    cell rows i j = rows !! i !! j
    build w h f = [[f i j | j <- [0..w-1]] | i <- [0..h-1]]

instance Matrix (SparseMatrix Int) where
    size m = (sparseMatrixWidth m, sparseMatrixHeight m)
    cell m i j = Map.findWithDefault 0 (i, j) (sparseMatrixElements m)
    build w h f = SparseMatrix w h (Map.fromList cells)
      where
        cells = [((i, j), x) | i <- [0..h-1], j <- [0..w-1], let x = f i j, x /= 0]

-- Реализуйте следующие функции
-- Единичная матрица
eye :: Matrix m => Int -> m
eye w
  | w < 0 = error "Отрицательный размер"
  | otherwise = build w w (\i j -> if i == j then 1 else 0)
-- Матрица, заполненная нулями
zero :: Matrix m => Int -> Int -> m
zero w h
  | w < 0 || h < 0 = error "Отрицательный размер"
  | otherwise = build w h (\_ _ -> 0)
-- Перемножение матриц
multiplyMatrix :: Matrix m => m -> m -> m
multiplyMatrix a b
  | wa /= hb = error "Несовместимые размеры матриц"
  | otherwise = build wb ha entry
  where
    (wa, ha) = size a
    (wb, hb) = size b
    entry i j = sum [cell a i k * cell b k j | k <- [0..wa-1]]
-- Определитель матрицы
determinant :: Matrix m => m -> Int
determinant m
  | w /= h = error "Матрица должна быть квадратной"
  | otherwise = det 0 [0..w-1]
  where
    (w, h) = size m
    det _ [] = 1
    det i cols = sum [sign * x * det (i + 1) (filter (/= j) cols)
                     | (sign, j) <- zip (cycle [1, -1]) cols,
                       let x = cell m i j, x /= 0]
