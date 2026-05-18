module Forward 
  ( neuronOutput
  , forwardFull
  , forward
  ) where

import Math
import Types

neuronOutput :: Neuron -> [Double] -> Double
neuronOutput neuron inputs = sigmoid (dot (weights neuron) inputs + bias neuron)

forwardFull :: Network -> [Double] -> (Double, Double, Double)
forwardFull network inputs = (h1, h2, o)
  where h1 = neuronOutput hidden1 inputs
        h2 = neuronOutput hidden2 inputs
        o = neuronOutput outNeuron [h1, h2]

forward :: Network -> [Double] -> Double
forward network inputs = (\(_, _, x) -> x) forwardFull network inputs