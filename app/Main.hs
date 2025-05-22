module Main where
import qualified Risk as R
import Control.Monad.Random (evalRand, mkStdGen)

main :: IO ()
main = do
  print (evalRand (R.successProb (R.Battlefield 5 5)) (mkStdGen 654123))
  -- print res2