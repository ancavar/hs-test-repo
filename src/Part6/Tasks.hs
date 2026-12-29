{-# LANGUAGE FlexibleInstances #-}

module Part6.Tasks where

import Data.Map
import Foreign (new)
import Util (notImplementedYet)

-- Разреженное представление матрицы. Все элементы, которых нет в sparseMatrixElements, считаются нулями
data SparseMatrix a = SparseMatrix
  { sparseMatrixWidth :: Int,
    sparseMatrixHeight :: Int,
    sparseMatrixElements :: Map (Int, Int) a
  }
  deriving (Show, Eq)

-- Определите класс типов "Матрица" с необходимыми (как вам кажется) операциями,
-- которые нужны, чтобы реализовать функции, представленные ниже
class Matrix mx where
  dimensionss :: mx -> (Int, Int)
  create :: Int -> Int -> mx
  setElement :: mx -> Int -> Int -> Int -> mx
  getElement :: mx -> Int -> Int -> Int

-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше
instance Matrix Int where
  dimensionss m = (1, 1)
  create w h = 0
  setElement m x y elem = elem
  getElement m x y = m

instance Matrix [[Int]] where
  dimensionss [] = (0, 0)
  dimensionss m@(hd : tl)
    | all ((== w) . length) tl = (w, length m)
    | otherwise = error "Matrix has unequal row lengths"
    where
      w = length hd

  create w h = replicate h $ replicate w 0

  setElement m w h elem = replace m w $ replace (m !! w) h elem
    where
      replace lst pos elem =
        let (x, _ : tl) = Prelude.splitAt pos lst
         in x ++ elem : tl

  getElement m w h = m !! w !! h

instance Matrix (SparseMatrix Int) where
  dimensionss m = (sparseMatrixWidth m, sparseMatrixHeight m)

  create w h = SparseMatrix w h empty

  setElement m w h elem =
    m
      { sparseMatrixElements =
          insert (w, h) elem (sparseMatrixElements m)
      }

  getElement m w h =
    case Data.Map.lookup (w, h) (sparseMatrixElements m) of
      Just elem -> elem
      Nothing -> 0

-- Реализуйте следующие функции
-- Единичная матрица
eye :: (Matrix m) => Int -> m
eye w = helper 0 (create w w)
  where
    helper i m
      | i >= w = m
      | otherwise = helper (i + 1) (setElement m i i 1)

-- Матрица, заполненная нулями
zero :: (Matrix m) => Int -> Int -> m
zero w h = create w h

-- Перемножение матриц
multiplyMatrix :: (Matrix m) => m -> m -> m
multiplyMatrix ma mb
  | wma /= hmb = error "First operand's width is not equal to second's height"
  | otherwise = Prelude.foldl update result positions
  where
    (wma, hma) = dimensionss ma
    (wmb, hmb) = dimensionss mb

    result = create wmb hma

    positions =
      [(i, j) | i <- [0 .. hma - 1], j <- [0 .. wmb - 1]]

    update acc (i, j) =
      setElement acc i j (calcElem i j)

    calcElem i j =
      sum [getElement ma i k * getElement mb k j | k <- [0 .. wma - 1]]

-- Определитель матрицы
determinant :: (Matrix m) => m -> Int
determinant m
  | w /= h = error "Matrix is not square"
  | otherwise = helper 0 [0 .. w - 1]
  where
    (w, h) = dimensionss m

    helper _ [] = 1
    helper row cols = alt (Prelude.map term cols)
      where
        term col =
          getElement m row col * helper (row + 1) (Prelude.filter (/= col) cols)

    alt [] = 0
    alt (x : xs) = x - alt xs
