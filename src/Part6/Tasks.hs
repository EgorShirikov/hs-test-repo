{-# LANGUAGE FlexibleInstances #-}
module Part6.Tasks where

import Data.Map (Map)
import qualified Data.Map as Map
import Data.Ratio (numerator)

data SparseMatrix a = SparseMatrix {
    sparseMatrixWidth :: Int,
    sparseMatrixHeight :: Int,
    sparseMatrixElements :: Map (Int, Int) a
} deriving (Show, Eq)

class Matrix mx where
    matrixWidth :: mx -> Int
    matrixHeight :: mx -> Int
    matrixEntry :: mx -> Int -> Int -> Int
    generateMatrix :: Int -> Int -> (Int -> Int -> Int) -> mx

instance Matrix Int where
    matrixWidth _ = 1
    matrixHeight _ = 1
    matrixEntry value 0 0 = value
    matrixEntry _ _ _ = error "matrixEntry: scalar index out of bounds"
    generateMatrix 1 1 f = f 0 0
    generateMatrix _ _ _ = error "generateMatrix: scalar matrix must be 1x1"

instance Matrix [[Int]] where
    matrixWidth [] = 0
    matrixWidth (row:rows)
        | all ((== length row) . length) rows = length row
        | otherwise = error "matrixWidth: ragged matrix"
    matrixHeight = length
    matrixEntry rows x y = rows !! y !! x
    generateMatrix w h f
        | w < 0 || h < 0 = error "generateMatrix: negative dimension"
        | otherwise = [[f x y | x <- [0..w-1]] | y <- [0..h-1]]

instance Matrix (SparseMatrix Int) where
    matrixWidth = sparseMatrixWidth
    matrixHeight = sparseMatrixHeight
    matrixEntry matrix x y = Map.findWithDefault 0 (x,y) (sparseMatrixElements matrix)
    generateMatrix w h f
        | w < 0 || h < 0 = error "generateMatrix: negative dimension"
        | otherwise = SparseMatrix w h (Map.fromList
            [((x,y), value) | y <- [0..h-1], x <- [0..w-1],
                              let value = f x y, value /= 0])

eye :: Matrix m => Int -> m
eye w = generateMatrix w w (\x y -> if x == y then 1 else 0)

zero :: Matrix m => Int -> Int -> m
zero w h = generateMatrix w h (\_ _ -> 0)

multiplyMatrix :: Matrix m => m -> m -> m
multiplyMatrix left right
    | matrixWidth left /= matrixHeight right = error "multiplyMatrix: incompatible dimensions"
    | otherwise = generateMatrix (matrixWidth right) (matrixHeight left)
        (\x y -> sum [matrixEntry left k y * matrixEntry right x k
                     | k <- [0..matrixWidth left-1]])

determinant :: Matrix m => m -> Int
determinant matrix
    | matrixWidth matrix /= matrixHeight matrix = error "determinant: non-square matrix"
    | otherwise = fromInteger (numerator (eliminate rows))
    where
        rows = [[fromIntegral (matrixEntry matrix x y) :: Rational
                 | x <- [0..matrixWidth matrix-1]] | y <- [0..matrixHeight matrix-1]]
        eliminate [] = 1
        eliminate (row@(pivot:values):rest)
            | pivot /= 0 = pivot * eliminate
                [zipWith (-) otherValues (map (* (first / pivot)) values)
                 | (first:otherValues) <- rest]
            | otherwise = case break hasPivot rest of
                (_, []) -> 0
                (before, pivotRow:after) ->
                    negate (eliminate (pivotRow : before ++ (row:after)))
        eliminate _ = error "determinant: invalid row dimensions"
        hasPivot (first:_) = first /= 0
        hasPivot [] = False
