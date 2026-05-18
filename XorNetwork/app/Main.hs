module Main (main) where

import Dataset
import Forward
import Loss
import Training
import Types
import Text.Printf (printf)
import Text.Read (readMaybe)
import System.IO (hFlush, stdout)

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

parseTwoNumbers :: String -> Maybe [Double]
parseTwoNumbers input =
  case mapM readMaybe (words input) of
    Just [x1, x2] -> Just [x1, x2]
    _ -> Nothing

interaction :: Network -> IO ()
interaction net =
  putStrLn "Enter two numbers, e.g. 1 0" >>
  putStrLn "Type q to exit." >>
  
  loop
  where
    loop =

      putStr "> " >>
      hFlush stdout >>
      getLine >>= \line ->
      
      if line == "q"
        then putStrLn "Bye!"
        else
          case parseTwoNumbers line of
            Nothing -> 
              putStrLn "Please, enter exactly two numbers, like: 0 1" >>
              loop
            Just xs ->
              let prediction = forward net xs
                  roundedP = roundPrediction prediction
              in
                putStrLn ("Prediction: " ++ show prediction) >>
                putStrLn ("XOR result: " ++ show roundedP) >>
                loop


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
      printf "Final loss: %.8f\n" (averageLoss trainedNetwork xorData) >>
      interaction trainedNetwork
