module Main (main) where

import Dataset
import Forward
import Loss
import Training
import Types
import Text.Printf (printf)

roundPrediction :: Double -> Int
roundPrediction p = if p >= 0.5 then 1 else 0

printPrediction :: Network -> TrainingExample -> IO ()
printPrediction net example =
  let prediction = forward net (inputs example)
      roundedP = roundPrediction prediction
  in
    putStrLn ("Input: " ++ show (inputs example)) >>
    printf "Prediction: %.5f\n" prediction >>
    putStrLn ("Rounded: " ++ show roundedP) >>
    putStrLn ("Target: " ++ show (target example)) >>
    putStrLn ""

main :: IO ()
main = 
  let learningRate = 0.5
      epochs = 20000
  in
    randomNetwork >>= \initialNetwork ->
    putStrLn "Before training:" >>
    mapM_ (printPrediction initialNetwork) xorData >>
    putStrLn ("Initial loss: " ++ show (averageLoss initialNetwork xorData)) >>
    putStrLn "" >>
    
    let 
      trainedNetwork = trainMany epochs learningRate initialNetwork xorData
    in
      putStrLn ("After training for " ++ show epochs ++ " epochs:") >>
      mapM_ (printPrediction trainedNetwork) xorData >>
      printf "Final loss: %.8f\n" (averageLoss trainedNetwork xorData)
