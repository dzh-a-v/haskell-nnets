-- AI generated

module Training
  ( trainOne
  , trainEpoch
  , trainMany
  ) where

import Data.List (foldl')

import Forward
import Math
import Types

trainOne :: Double -> Network -> TrainingExample -> Network
trainOne learningRate network (TrainingExample xs y) =
  let [x1, x2] = xs

      Neuron [w11, w12] b1 = hidden1 network
      Neuron [w21, w22] b2 = hidden2 network
      Neuron [v1, v2] bo   = outNeuron network

      (h1, h2, o) = forwardFull network xs

      deltaO =
        (o - y) * sigmoid' o

      deltaH1 =
        deltaO * v1 * sigmoid' h1

      deltaH2 =
        deltaO * v2 * sigmoid' h2

      gradV1 = deltaO * h1
      gradV2 = deltaO * h2
      gradBo = deltaO

      gradW11 = deltaH1 * x1
      gradW12 = deltaH1 * x2
      gradB1  = deltaH1

      gradW21 = deltaH2 * x1
      gradW22 = deltaH2 * x2
      gradB2  = deltaH2

      hidden1' =
        Neuron
          [ w11 - learningRate * gradW11
          , w12 - learningRate * gradW12
          ]
          (b1 - learningRate * gradB1)

      hidden2' =
        Neuron
          [ w21 - learningRate * gradW21
          , w22 - learningRate * gradW22
          ]
          (b2 - learningRate * gradB2)

      output' =
        Neuron
          [ v1 - learningRate * gradV1
          , v2 - learningRate * gradV2
          ]
          (bo - learningRate * gradBo)

  in Network hidden1' hidden2' output'

trainEpoch :: Double -> Network -> [TrainingExample] -> Network
trainEpoch learningRate network examples =
  foldl' (trainOne learningRate) network examples

trainMany :: Int -> Double -> Network -> [TrainingExample] -> Network
trainMany epochs learningRate network examples =
  go epochs network
  where
    go 0 net = net
    go n net =
      let net' = trainEpoch learningRate net examples
      in net' `seq` go (n - 1) net'