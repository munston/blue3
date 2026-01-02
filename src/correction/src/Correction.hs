{-# LANGUAGE ScopedTypeVariables #-}

module Correction
    ( -- Types
      CorrectionMatrix
    , CVConfig(..)
      -- Core functions
    , computeCorrectionMatrix
    , applyCorrection
      -- Complete workflow
    , testCorrection
    ) where

import MatrixInversion (Matrix, matTranspose, matMul, invertMatrix)
import Taylor (TaylorTower, TaylorCoeffs, buildTaylorTower, unrollTaylorTowerWithPadding, factorial, vandermonde)

-- Types
type CorrectionMatrix = Matrix

-- Configuration: just need CV length and time step
data CVConfig = CVConfig
    { cvLength :: Int       -- How many recent points to leave out for CV
    , deltaT :: Double      -- Time step spacing
    } deriving (Show, Eq)

-- ============================================================================
-- Correction Matrix Computation (Data-Independent)
-- ============================================================================

-- Compute the correction matrix B
-- B = (M_K^T M_K)^(-1) M_K^T M_H
-- Uses Vandermonde matrices on the CV segment indices
computeCorrectionMatrix :: Int          -- Full history length (including CV)
                        -> CVConfig     -- CV configuration  
                        -> Maybe CorrectionMatrix
computeCorrectionMatrix fullHistLen config = do
    let cvLen = cvLength config
        dt = deltaT config
        
        -- Orders are determined by CV split
        -- Order = (number of coefficients - 1)
        reducedHistLen = fullHistLen - cvLen
        reducedOrder = reducedHistLen - 1  -- K
        fullOrder = fullHistLen - 1         -- H
    
    -- Validate
    let reducedHistLen = fullHistLen - cvLen
    
    if cvLen < 1 || reducedHistLen < 1
        then Nothing
        else do
            -- Use ALL coefficient positions [0..fullHistLen-1]
            -- This gives us the relationship between the full and reduced representations
            let indices = [0 .. fullHistLen - 1]  -- [0..24] for 25 points
                reducedOrder = reducedHistLen - 1   -- 14 (for 15 coeffs)
                fullOrder = fullHistLen - 1         -- 24 (for 25 coeffs)
            
            -- Design matrices: evaluate polynomials at all positions
            let mH_raw = vandermonde indices dt fullOrder     -- 25×25
                mK_raw = vandermonde indices dt reducedOrder  -- 25×15
            
            -- Column normalization for numerical stability
            -- Compute column norms
            let colNorms_K = [sqrt $ sum [row !! j ^ 2 | row <- mK_raw] | j <- [0..reducedOrder]]
                colNorms_H = [sqrt $ sum [row !! j ^ 2 | row <- mH_raw] | j <- [0..fullOrder]]
            
            -- Normalize columns
            let mK = [[row !! j / colNorms_K !! j | j <- [0..reducedOrder]] | row <- mK_raw]
                mH = [[row !! j / colNorms_H !! j | j <- [0..fullOrder]] | row <- mH_raw]
            
            -- Compute (M_K^T M_K + λI)^(-1) with Tikhonov regularization
            let mKt = matTranspose mK
                mKtmK = matMul mKt mK
                
                -- Add small regularization to diagonal for stability
                lambda = 1e-10  -- Regularization parameter
                regularized = [[mKtmK !! i !! j + (if i == j then lambda else 0) 
                               | j <- [0..reducedOrder]] 
                              | i <- [0..reducedOrder]]
            
            mKtmKinv <- invertMatrix regularized
            
            -- Compute B = (M_K^T M_K)^(-1) M_K^T M_H (in normalized space)
            let mKtmH = matMul mKt mH
                b_norm = matMul mKtmKinv mKtmH
            
            -- Transform B back to original space
            -- B_original[i,j] = B_norm[i,j] / colNorms_K[i] * colNorms_H[j]
            let b = [[b_norm !! i !! j / colNorms_K !! i * colNorms_H !! j 
                     | j <- [0..fullOrder]] 
                    | i <- [0..reducedOrder]]
            
            return b

-- ============================================================================
-- Apply Correction to Taylor Coefficients
-- ============================================================================

-- Matrix-vector multiplication
matVec :: Matrix -> [Double] -> [Double]
matVec m v = [sum $ zipWith (*) row v | row <- m]

-- Apply correction to reduced-order Taylor coefficients
-- T_K^corrected = T_K + B * (T_H - [T_K; 0...0])
applyCorrection :: TaylorCoeffs      -- T_K (reduced order from tower)
                -> TaylorCoeffs      -- T_H (full order from tower)
                -> CorrectionMatrix  -- B matrix
                -> TaylorCoeffs      -- T_K^corrected
applyCorrection tReduced tFull bMatrix = 
    zipWith (+) tReduced correction
  where
    -- Pad reduced coeffs with zeros to match full length
    tReducedPadded = tReduced ++ replicate (length tFull - length tReduced) 0
    -- Compute residual (what we're missing)
    residual = zipWith (-) tFull tReducedPadded
    -- Apply correction matrix
    correction = matVec bMatrix residual

-- ============================================================================
-- Complete Test Workflow
-- ============================================================================

-- Test the correction on a buffer sequence
-- Returns: (uncorrected predictions, corrected predictions, actual CV values)
testCorrection :: CVConfig 
               -> [Double]  -- Full buffer sequence (FIFO order: newest at head)
               -> Maybe ([Double], [Double], [Double])
testCorrection config buffer = do
    let cvLen = cvLength config
        
        -- Determine history lengths
        fullHistLen = length buffer           -- Uses ALL data
        reducedHistLen = length buffer - cvLen  -- Excludes CV
    
    -- Validate
    if fullHistLen < cvLen || reducedHistLen < 1
        then Nothing
        else do
            -- Split buffer
            let fullHistory = buffer                      -- All data
                reducedHistory = take reducedHistLen buffer  -- First (n-CV) points
                cvActual = drop reducedHistLen buffer     -- Last CV points
            
            -- Build towers and extract Taylor coefficients (last elements)
            let towerFull = buildTaylorTower fullHistory
                towerReduced = buildTaylorTower reducedHistory
                
                tFull = map last towerFull      -- Full-order Taylor coeffs
                tReduced = map last towerReduced -- Reduced-order Taylor coeffs
            
            -- Compute correction matrix
            bMatrix <- computeCorrectionMatrix fullHistLen config
            
            -- Apply correction
            let tCorrected = applyCorrection tReduced tFull bMatrix
            
            -- Pad and unroll to get predictions
            -- Padding = CV length (the gap between full and reduced)
            let totalPadding = cvLen
                predUncorrected = unrollTaylorTowerWithPadding towerReduced totalPadding
                -- Extract LAST cvLen values as CV predictions
                uncorrectedPreds = drop (length predUncorrected - cvLen) predUncorrected
                
                -- Unroll corrected coefficients with same padding
                correctedPreds = drop (length allCorrectedPreds - cvLen) allCorrectedPreds
                  where allCorrectedPreds = unrollCoeffs tCorrected totalPadding (deltaT config)
            
            return (uncorrectedPreds, correctedPreds, cvActual)
  where
    -- Unroll Taylor coefficients to get predictions
    unrollCoeffs coeffs nPred dt =
        let padded = coeffs ++ replicate nPred 0
        in unrollIter padded []
    
    unrollIter [x] acc = reverse (x : acc)
    unrollIter xs acc =
        let nextLevel = zipWith (+) xs (tail xs)
        in unrollIter nextLevel (head xs : acc)
    unrollIter [] acc = reverse acc
