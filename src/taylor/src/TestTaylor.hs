module TestTaylor where

import Taylor
import MatrixInversion (printMatrix)

main :: IO ()
main = do
    putStrLn "=== Taylor Tower Tests ==="
    putStrLn ""
    
    -- Test 1: Build and unroll tower (no prediction)
    putStrLn "Test 1: Build tower and unroll (reconstruction)"
    putStrLn "-----------------------------------------------"
    let history1 = [1, 4, 9, 16, 25]  -- x^2 for x=[1..5]
    putStrLn $ "History (recent at head): " ++ show history1
    
    let tower1 = buildTaylorTower history1
    putStrLn "\nTaylor tower (each level is higher derivative):"
    mapM_ (\(i, level) -> putStrLn $ "  Level " ++ show i ++ ": " ++ show level) 
          (zip [0..] tower1)
    
    let reconstructed = unrollTaylorTower tower1
    putStrLn $ "\nUnrolled (reconstructed): " ++ show reconstructed
    putStrLn $ "Original:                 " ++ show history1
    putStrLn $ "Match: " ++ show (reconstructed == history1)
    
    putStrLn ""
    
    -- Test 2: Prediction via zero-padding
    putStrLn "Test 2: Prediction via zero-padding the tower"
    putStrLn "----------------------------------------------"
    let history2 = [1, 4, 9, 16, 25]
    putStrLn $ "History: " ++ show history2
    
    let tower2 = buildTaylorTower history2
    
    putStrLn "\nTaylor tower:"
    mapM_ (\(i, level) -> putStrLn $ "  Level " ++ show i ++ ": " ++ show level) 
          (zip [0..] tower2)
    
    let predicted = unrollTaylorTowerWithPadding tower2 2  -- predict 2 steps
    putStrLn $ "\nUnrolled (with 2 predictions): " ++ show predicted
    putStrLn $ "Expected predictions at end: [36, 49] (x^2 for x=[6,7])"
