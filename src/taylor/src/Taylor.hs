{-# LANGUAGE ScopedTypeVariables #-}

module Taylor
    ( -- Types
      TaylorCoeffs
    , TaylorTower
    , Vector
    , MultiBuffer(..)
      -- Core functions
    , factorial
    , vandermonde
    , computeTaylorCoeffs
      -- Taylor tower operations
    , buildTaylorTower
    , unrollTaylorTower
    , unrollTaylorTowerWithPadding
    , padTowerWithZeros
      -- Buffer operations
    , bufferAverages
    ) where

import MatrixInversion (Matrix, matTranspose, matMul, invertMatrix)
import Buffer (Buffer(..), fromBuffer)
import Data.Maybe (mapMaybe)

-- Types
type TaylorCoeffs = [Double]     -- Taylor series coefficients (for BLUE method)
type TaylorTower = [[Double]]    -- Tower of differences, indexed by derivative order
type Vector = [Double]           -- 1D vector

-- Multiple buffers in sequence
data MultiBuffer a = MultiBuffer [Buffer a] deriving (Read, Show)

-- ============================================================================
-- Taylor Tower Operations (Your Finite Difference Approach)
-- ============================================================================

-- Build Taylor tower via repeated finite differences
-- Each level is one higher derivative
-- Input is REVERSED first so we anchor at chronologically first (oldest) value
-- Note: FIFO buffer has most recent at head, oldest at tail
-- We reverse to get [oldest...newest] then compute differences
buildTaylorTower :: [Double] -> TaylorTower
buildTaylorTower xs = buildTower (reverse xs) []
  where
    buildTower [] tower = reverse tower
    buildTower [x] tower = reverse ([x] : tower)
    buildTower xs tower = buildTower diffs (xs : tower)
      where
        diffs = zipWith (-) xs (tail xs)  -- forward differences in chronological time

-- Unroll Taylor tower to reconstruct/predict values
-- This is the INVERSE of building the tower
-- Algorithm:
--   1. Read off first (head) elements from each level
--   2. Iteratively unroll by taking head and adding to tail elements
--   3. Accumulate heads to build the result sequence
unrollTaylorTower :: TaylorTower -> [Double]
unrollTaylorTower tower = unrollTaylorTowerWithPadding tower 0

-- Unroll with prediction: pad the last-element sequence before unrolling  
unrollTaylorTowerWithPadding :: TaylorTower -> Int -> [Double]
unrollTaylorTowerWithPadding [] _ = []
unrollTaylorTowerWithPadding tower nPred = 
    let lastElements = map last tower  -- [1,3,2,0,0] for the example
        padded = lastElements ++ replicate nPred 0  -- APPEND zeros (higher derivatives)
    in unrollIter padded []
  where
    -- Iterative unrolling: apply zipWith (+) xs (tail xs), collecting heads
    unrollIter :: [Double] -> [Double] -> [Double]
    unrollIter [x] acc = reverse (x : acc)  -- base case: return accumulated heads
    unrollIter xs acc = 
        let nextLevel = zipWith (+) xs (tail xs)  -- xs[i] + xs[i+1]
        in unrollIter nextLevel (head xs : acc)  -- accumulate head, continue
    unrollIter [] acc = reverse acc

-- Pad tower with zeros at the top to enable prediction
-- nZeros = number of steps to predict into future
-- Tower structure: [base, ..., top], so we pad the LAST element
padTowerWithZeros :: Int -> TaylorTower -> TaylorTower
padTowerWithZeros nZeros [] = []
padTowerWithZeros nZeros tower = 
    init tower ++ [replicate nZeros 0 ++ last tower]

-- ============================================================================
-- Buffer Averaging
-- ============================================================================

-- Average a single buffer (only if full)
bufferAverage :: Buffer Double -> Maybe Double
bufferAverage (Buffer i xs) 
    | length xs /= i = Nothing
    | otherwise = Just $ sum xs / fromIntegral (length xs)

-- Get averages from a MultiBuffer (only if all buffers are full)
-- Returns Nothing if any buffer is not full
bufferAverages :: MultiBuffer Double -> Maybe [Double]
bufferAverages (MultiBuffer buffers) = 
    case mapMaybe bufferAverage buffers of
        avgs | length avgs == length buffers -> Just avgs
        _ -> Nothing

-- ============================================================================
-- Basic Utilities
-- ============================================================================

-- Compute factorial
factorial :: Int -> Double
factorial 0 = 1
factorial n = fromIntegral n * factorial (n - 1)

-- ============================================================================
-- Vandermonde Matrix Construction (For BLUE Correction Method)
-- ============================================================================

-- Construct Vandermonde design matrix for Taylor series
-- Rows correspond to time indices, columns to Taylor terms
-- vandermonde [0,1,2] dt order creates matrix where:
--   row i, col j = (i * dt)^j / j!
vandermonde :: [Int] -> Double -> Int -> Matrix
vandermonde indices dt order =
    [[ (fromIntegral idx * dt)^i / factorial i 
     | i <- [0..order]] 
    | idx <- indices]

-- ============================================================================
-- BLUE Taylor Coefficient Computation (Correction Matrix Approach)
-- ============================================================================

-- Matrix-vector multiplication
matVec :: Matrix -> Vector -> Vector
matVec m v = [sum $ zipWith (*) row v | row <- m]

-- Compute Taylor coefficients from history using least squares
-- This is for the correction matrix B approach from ChatGPT conversation
-- It fits a polynomial to averaged buffer values via normal equations
computeTaylorCoeffs :: [Double] -> Double -> Int -> Maybe TaylorCoeffs
computeTaylorCoeffs historyValues dt order = do
    let n = length historyValues
        indices = [0..n-1]
        m = vandermonde indices dt order
        mt = matTranspose m
        mtm = matMul mt m
    
    mtmInv <- invertMatrix mtm
    let mtb = matVec mt historyValues
        coeffs = matVec mtmInv mtb
    return coeffs
