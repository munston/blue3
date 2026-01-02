module TestCorrection where

import Correction
import Taylor (buildTaylorTower, unrollTaylorTowerWithPadding, vandermonde)
import MatrixInversion (printMatrix, matTranspose, matMul, invertMatrix)
import Text.Printf (printf)

main :: IO ()
main = do
    putStrLn "=== BLUE Tower Correction Test ==="
    putStrLn ""
    putStrLn "Following the correct workflow:"
    putStrLn "1. Select CV length"
    putStrLn "2. Calculate full and reduced Taylor series (towers)"
    putStrLn "3. Pad reduced to length of full"
    putStrLn "4. Unroll reduced uncorrected predictions"
    putStrLn "5. Calculate uncorrected error"
    putStrLn "6. Construct correction matrix B"
    putStrLn "7. Apply correction to reduced coefficients"
    putStrLn "8. Unroll corrected corrected predictions"
    putStrLn "9. Compare errors (should show improvement)"
    putStrLn ""
    putStrLn "=========================================="
    putStrLn ""
    
    -- Example: sine wave with slight noise over [0, π/4] with 25 points
    let n = 25
        -- Pure sine wave
        pureSine = [sin (fromIntegral x * pi / 4 / fromIntegral (n-1)) | x <- [0..n-1]]
        -- Add very slight noise (0.1% of signal)
        noise i = 0.0000000005 * sin (fromIntegral i * 123.456)  -- 0.1% noise
        buffer = [pureSine !! i + noise i | i <- [0..n-1]]
        config = CVConfig { cvLength = 12, deltaT = pi/4/fromIntegral (n-1) }  -- CV = 12
    
    putStrLn "Test Data: f(x) = sin(x) + slight noise over [0, pi/4] with 25 points"
    putStrLn $ "Buffer has " ++ show (length buffer) ++ " points (chronological order)"
    putStrLn $ "  Noise level: ~0.1% of signal (very slight)"
    putStrLn $ "  CV length: 12"
    putStrLn $ "  Reduced history: 13 points"
    putStrLn ""
    putStrLn "Note: Sine has infinite derivatives, so reduced order can't capture it perfectly"
    putStrLn "      This should show improvement with correction!"
    putStrLn ""
    putStrLn ""
    
    putStrLn "Comparison: Pure sine vs Noisy buffer (first 10 points):"
    mapM_ (\i -> putStrLn $ "  " ++ printf "%2d" i ++ ": pure=" ++ printf "%.8f" (pureSine !! i) ++ 
                            "  noisy=" ++ printf "%.8f" (buffer !! i) ++ 
                            "  noise=" ++ printf "%.8f" (buffer !! i - pureSine !! i)) [0..9]
    putStrLn ""
    
    -- Step 1: CV length selected
    putStrLn "Step 1: CV Length"
    putStrLn "-----------------"
    putStrLn $ "CV length = " ++ show (cvLength config)
    putStrLn ""
    
    let cvLen = cvLength config
        fullHistLen = length buffer              -- 25 points - uses ALL data
        reducedHistLen = length buffer - cvLen   -- 25 - 10 = 15 points
        
        fullHistory = buffer                     -- All 25 points
        reducedHistory = take reducedHistLen buffer  -- First 15 points
        cvActual = drop reducedHistLen buffer    -- Last 10 points
    
    putStrLn $ "Full history length: " ++ show fullHistLen ++ " points (all data)"
    putStrLn $ "Reduced history length: " ++ show reducedHistLen ++ " points (excludes CV)"
    putStrLn $ "CV actual values: " ++ show cvActual
    putStrLn ""
    
    -- Step 2: Build towers
    putStrLn "Step 2: Build Towers"
    putStrLn "--------------------"
    let towerFull = buildTaylorTower fullHistory
        towerReduced = buildTaylorTower reducedHistory
    
    putStrLn $ "Full tower (from all " ++ show fullHistLen ++ " points, " ++ show (length towerFull) ++ " levels):"
    mapM_ print towerFull
    putStrLn ""
    
    putStrLn $ "Reduced tower (from first " ++ show reducedHistLen ++ " points, " ++ show (length towerReduced) ++ " levels):"
    mapM_ print towerReduced
    putStrLn ""
    
    -- Extract Taylor coefficients
    let tFull = map last towerFull
        tReduced = map last towerReduced
    
    putStrLn $ "Full Taylor coefficients: " ++ show tFull
    putStrLn $ "Reduced Taylor coefficients: " ++ show tReduced
    putStrLn ""
    
    -- Step 3 & 4: Pad and unroll reduced
    putStrLn "Step 3 & 4: Pad and Unroll Reduced"
    putStrLn "-----------------------------------"
    putStrLn $ "Reduced Taylor coefficients: " ++ show tReduced
    
    -- Padding needed = CV length (the gap between full and reduced)
    let totalPadding = cvLen
    putStrLn $ "Padding needed: " ++ show totalPadding ++ " zeros (= CV length)"
    
    let paddedReduced = tReduced ++ replicate totalPadding 0
    putStrLn $ "Padded reduced Taylor coeffs: " ++ show paddedReduced
    putStrLn $ "  (Length: " ++ show (length paddedReduced) ++ ", matches full: " ++ show (length tFull) ++ ")"
    putStrLn ""
    
    let predUncorrected = unrollTaylorTowerWithPadding towerReduced totalPadding
    putStrLn "Full unrolled sequence from reduced tower:"
    putStrLn $ "  " ++ show predUncorrected
    putStrLn $ "  (Length: " ++ show (length predUncorrected) ++ ")"
    putStrLn ""
    
    -- Extract LAST cvLen values as CV predictions
    let uncorrectedPreds = drop (length predUncorrected - cvLen) predUncorrected
    
    putStrLn "Comparison of CV predictions:"
    putStrLn $ "  CV actual:              " ++ show cvActual
    putStrLn $ "  Uncorrected predictions: " ++ show uncorrectedPreds
    putStrLn ""
    
    -- Step 5: Calculate uncorrected error
    putStrLn "Step 5: Uncorrected Error"
    putStrLn "-------------------------"
    let errorUncorrected = sum $ zipWith (\a p -> (a - p)^2) cvActual uncorrectedPreds
    putStrLn $ "MSE (uncorrected): " ++ show errorUncorrected
    putStrLn ""
    
    -- Step 6: Construct correction matrix
    putStrLn "Step 6: Correction Matrix B"
    putStrLn "---------------------------"
    putStrLn "Parameters for B matrix computation:"
    putStrLn $ "  Total buffer length: " ++ show fullHistLen ++ " -> " ++ show fullHistLen ++ " coefficients"
    putStrLn $ "  Reduced history length: " ++ show reducedHistLen ++ " -> " ++ show reducedHistLen ++ " coefficients"
    putStrLn $ "  CV length: " ++ show cvLen ++ " (for data split only)"
    putStrLn ""
    putStrLn "  Matrix dimensions:"
    putStrLn $ "    M_K: " ++ show fullHistLen ++ "×" ++ show reducedHistLen
    putStrLn $ "    M_H: " ++ show fullHistLen ++ "×" ++ show fullHistLen
    putStrLn $ "    B: " ++ show reducedHistLen ++ "×" ++ show fullHistLen
    putStrLn ""
    
    putStrLn ""
    putStrLn "SANITY CHECK: Testing inversion with simple 3×3 matrix..."
    let testMatrix = [[2,1,0],[1,2,1],[0,1,2]] :: [[Double]]
    case invertMatrix testMatrix of
        Nothing -> putStrLn "  FAILED: Even simple matrix inversion failed!"
        Just inv -> putStrLn "  SUCCESS: Basic inversion works"
    putStrLn ""
    
    -- Try to compute and show internal details for debugging
    let reducedHistLen = fullHistLen - cvLen
        indices = [0 .. fullHistLen - 1]
        reducedOrder = reducedHistLen - 1
        fullOrder = fullHistLen - 1
        dt = deltaT config
        
    putStrLn "DEBUG: Matrix construction details:"
    putStrLn $ "  Indices: [0.." ++ show (fullHistLen - 1) ++ "]"
    putStrLn $ "  dt = " ++ show dt
    putStrLn $ "  reducedOrder = " ++ show reducedOrder
    putStrLn $ "  fullOrder = " ++ show fullOrder
    putStrLn ""
    
    -- Build matrices for inspection
    let mH_raw = vandermonde indices dt fullOrder     -- 25×25
        mK_raw = vandermonde indices dt reducedOrder  -- 25×15
        
        -- Column normalization
        colNorms_K = [sqrt $ sum [row !! j ^ 2 | row <- mK_raw] | j <- [0..reducedOrder]]
        colNorms_H = [sqrt $ sum [row !! j ^ 2 | row <- mH_raw] | j <- [0..fullOrder]]
        
        mK = [[row !! j / colNorms_K !! j | j <- [0..reducedOrder]] | row <- mK_raw]
        mH = [[row !! j / colNorms_H !! j | j <- [0..fullOrder]] | row <- mH_raw]
        
        mKt = matTranspose mK
        mKtmK = matMul mKt mK
    
    putStrLn "Matrix M_K (unnormalized) - first 3 rows:"
    mapM_ print (take 3 mK_raw)
    putStrLn ""
    
    putStrLn "Column norms of M_K:"
    print colNorms_K
    putStrLn ""
    
    putStrLn "Matrix M_K (normalized) - first 3 rows:"
    mapM_ print (take 3 mK)
    putStrLn ""
    
    -- Check for numerical issues in raw matrix
    let hasNaN = any (any isNaN) mK_raw
        hasInf = any (any isInfinite) mK_raw
    putStrLn $ "M_K (raw) contains NaN: " ++ show hasNaN
    putStrLn $ "M_K (raw) contains Inf: " ++ show hasInf
    putStrLn ""
    
    putStrLn "Matrix M_K^T M_K (normalized, 15×15) - first 3 rows:"
    mapM_ print (take 3 mKtmK)
    putStrLn ""
    
    putStrLn $ "Diagonal of M_K^T M_K (normalized):"
    let diag = [mKtmK !! i !! i | i <- [0..reducedOrder]]
    print diag
    putStrLn $ "  Min diagonal: " ++ show (minimum diag)
    putStrLn $ "  Max diagonal: " ++ show (maximum diag)
    putStrLn $ "  Ratio (condition estimate): " ++ show (maximum diag / minimum diag)
    putStrLn $ "  IMPROVEMENT: Was 1.16e26, now should be much better!"
    putStrLn ""
    
    putStrLn "Attempting inversion..."
    
    -- Try without regularization first
    case invertMatrix mKtmK of
        Nothing -> putStrLn "  FAILED (no regularization): Matrix is singular"
        Just inv -> putStrLn "  SUCCESS (no regularization): Inversion worked!"
    
    -- Try with regularization
    let lambda = 1e-15
        regularized = [[mKtmK !! i !! j + (if i == j then lambda else 0) 
                       | j <- [0..reducedOrder]] 
                      | i <- [0..reducedOrder]]
    
    putStrLn $ "\nAttempting with Tikhonov regularization (lambda = " ++ show lambda ++ ")..."
    case invertMatrix regularized of
        Nothing -> putStrLn "  FAILED: Still singular even with regularization"
        Just inv -> do
            putStrLn "  SUCCESS: Regularization worked!"
            putStrLn "  Inverse diagonal:"
            print [inv !! i !! i | i <- [0..reducedOrder]]
    putStrLn ""
    
    case computeCorrectionMatrix fullHistLen config of
        Nothing -> do
            putStrLn "Failed to compute B matrix (matrix inversion failed)"
            putStrLn ""
        Just bMatrix -> do
            putStrLn "B matrix:"
            printMatrix bMatrix
            putStrLn ""
            
            -- Step 7: Apply correction
            putStrLn "Step 7: Apply Correction"
            putStrLn "------------------------"
            let tCorrected = applyCorrection tReduced tFull bMatrix
            
            putStrLn $ "Reduced coeffs (5): " ++ show tReduced
            putStrLn $ "Corrected coeffs (5): " ++ show tCorrected
            putStrLn $ "  (Still 5 elements - need to re-pad for unrolling)"
            putStrLn ""
            
            -- Step 8: Re-pad and unroll corrected
            putStrLn "Step 8: Re-pad and Unroll Corrected"
            putStrLn "------------------------------------"
            let paddedCorrected = tCorrected ++ replicate cvLen 0
            putStrLn $ "Re-padded corrected: " ++ show paddedCorrected
            
            let allCorrectedPreds = unrollCoeffs tCorrected cvLen (deltaT config)
                correctedPreds = drop (length allCorrectedPreds - cvLen) allCorrectedPreds
            
            putStrLn $ "Corrected predictions (last " ++ show cvLen ++ "): " ++ show correctedPreds
            putStrLn ""
            
            -- Visual comparison of CV segment only
            putStrLn "=========================================="
            putStrLn "CV SEGMENT COMPARISON (indices 10-24)"
            putStrLn "=========================================="
            putStrLn ""
            putStrLn "Point-by-point comparison:"
            putStrLn "  Index | Pure Sine   | Noisy CV    | Uncorrected | Corrected   | Unc.Err    | Corr.Err"
            putStrLn "  ------|-------------|-------------|-------------|-------------|------------|----------"
            mapM_ (\i -> do
                let idx = reducedHistLen + i
                    pure = pureSine !! idx
                    noisy = buffer !! idx
                    unc = predUncorrected !! idx
                    corr = allCorrectedPreds !! idx
                    errUnc = abs (pure - unc)
                    errCorr = abs (pure - corr)
                putStrLn $ "  " ++ printf "%2d" idx ++ "    | " ++ 
                           printf "%.8f" pure ++ "  | " ++
                           printf "%.8f" noisy ++ "  | " ++
                           printf "%.8f" unc ++ "  | " ++
                           printf "%.8f" corr ++ "  | " ++
                           printf "%.8f" errUnc ++ " | " ++
                           printf "%.8f" errCorr
                ) [0 .. cvLen - 1]
            putStrLn ""
            putStrLn "=========================================="
            putStrLn ""
            
            -- Step 9: Compare
            putStrLn "Step 9: Compare Errors"
            putStrLn "----------------------"
            
            -- Pure sine for reference (ground truth)
            let pureSine = [sin (fromIntegral x * pi / 4 / fromIntegral (n-1)) | x <- [0..n-1]]
                pureSineCV = drop reducedHistLen pureSine
            
            -- Errors vs noisy CV data
            let errorUncorrected = sum $ zipWith (\a p -> (a - p)^2) cvActual uncorrectedPreds
                errorCorrected = sum $ zipWith (\a p -> (a - p)^2) cvActual correctedPreds
                improvement = (errorUncorrected - errorCorrected) / errorUncorrected * 100
                
                -- Errors vs pure sine (ground truth)
                errorUncorrectedPure = sum $ zipWith (\a p -> (a - p)^2) pureSineCV uncorrectedPreds
                errorCorrectedPure = sum $ zipWith (\a p -> (a - p)^2) pureSineCV correctedPreds
                improvementPure = (errorUncorrectedPure - errorCorrectedPure) / errorUncorrectedPure * 100
                
                -- Full sequence errors (buffer is noisy)
                fullErrorUnc = sum $ zipWith (\a p -> (a - p)^2) buffer predUncorrected
                fullErrorCorr = sum $ zipWith (\a p -> (a - p)^2) buffer allCorrectedPreds
                fullImprovement = (fullErrorUnc - fullErrorCorr) / fullErrorUnc * 100
                
                -- Full sequence vs pure sine
                fullErrorUncPure = sum $ zipWith (\a p -> (a - p)^2) pureSine predUncorrected
                fullErrorCorrPure = sum $ zipWith (\a p -> (a - p)^2) pureSine allCorrectedPreds
                fullImprovementPure = (fullErrorUncPure - fullErrorCorrPure) / fullErrorUncPure * 100
            
            putStrLn "CV Segment Predictions (last 15 points):"
            putStrLn $ "  Noisy CV values:         " ++ show cvActual
            putStrLn $ "  Pure sine (ground truth):" ++ show pureSineCV
            putStrLn $ "  Uncorrected predictions: " ++ show uncorrectedPreds  
            putStrLn $ "  Corrected predictions:   " ++ show correctedPreds
            putStrLn ""
            
            putStrLn "Errors vs Noisy CV data:"
            putStrLn $ "  MSE (uncorrected): " ++ printf "%.8f" errorUncorrected
            putStrLn $ "  MSE (corrected):   " ++ printf "%.8f" errorCorrected
            putStrLn $ "  Improvement: " ++ printf "%.2f" improvement ++ "%"
            putStrLn ""
            
            putStrLn "Errors vs Pure Sine (ground truth):"
            putStrLn $ "  MSE (uncorrected): " ++ printf "%.8f" errorUncorrectedPure
            putStrLn $ "  MSE (corrected):   " ++ printf "%.8f" errorCorrectedPure
            putStrLn $ "  Improvement: " ++ printf "%.2f" improvementPure ++ "%"
            putStrLn ""
            
            putStrLn "Full Sequence (all 25 points) vs Noisy buffer:"
            putStrLn $ "  MSE (uncorrected): " ++ printf "%.8f" fullErrorUnc
            putStrLn $ "  MSE (corrected):   " ++ printf "%.8f" fullErrorCorr
            putStrLn $ "  Improvement: " ++ printf "%.2f" fullImprovement ++ "%"
            putStrLn ""
            
            putStrLn "Full Sequence (all 25 points) vs Pure sine:"
            putStrLn $ "  MSE (uncorrected): " ++ printf "%.8f" fullErrorUncPure
            putStrLn $ "  MSE (corrected):   " ++ printf "%.8f" fullErrorCorrPure
            putStrLn $ "  Improvement: " ++ printf "%.2f" fullImprovementPure ++ "%"

-- Helper to unroll coefficients
unrollCoeffs coeffs nPred dt =
    let padded = coeffs ++ replicate nPred 0
    in unrollIter padded []
  where
    unrollIter [x] acc = reverse (x : acc)
    unrollIter xs acc =
        let nextLevel = zipWith (+) xs (tail xs)
        in unrollIter nextLevel (head xs : acc)
    unrollIter [] acc = reverse acc
