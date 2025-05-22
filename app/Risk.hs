{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Risk where

import Control.Monad.Random
import Data.List (sortBy)

------------------------------------------------------------
-- Die values

newtype DieValue = DV {unDV :: Int}
  deriving (Eq, Ord, Show, Num)

first :: (a -> b) -> (a, c) -> (b, c)
first f (a, c) = (f a, c)

instance Random DieValue where
  random = first DV . randomR (1, 6)
  randomR (low, hi) = first DV . randomR (max 1 (unDV low), min 6 (unDV hi))

die :: Rand StdGen DieValue
die = getRandom

------------------------------------------------------------
-- Risk

type Army = Int

data Battlefield = Battlefield {attackers :: Army, defenders :: Army} deriving Show

rollNTimes :: Int -> Rand StdGen [DieValue]
rollNTimes n = replicateM n die

sortRolls :: Rand StdGen [DieValue] -> Rand StdGen [DieValue]
sortRolls = fmap (sortBy (flip compare))

fight :: Int -> Int -> Rand StdGen [DieValue]
fight attN defN =
  liftA2
    (zipWith (-))
    (sortRolls $ rollNTimes attN)
    (sortRolls $ rollNTimes defN)

-- ex2
battle :: Battlefield -> Rand StdGen Battlefield
battle b@(Battlefield a d) =
  fmap
    ( foldr
        ( \res (Battlefield x y) ->
            if res > 0
              then Battlefield x (y - 1)
              else Battlefield (x - 1) y
        )
        b
    )
    (fight (min 3 (a-1)) (min 2 d)) -- attacker needs to leave one behind and at most 3
                                    -- defender can do at most 2

-- ex3
invade :: Battlefield -> Rand StdGen Battlefield
invade b
  | stopInvade b = return b
  | otherwise = battle b >>= invade
  where stopInvade (Battlefield a d) = a < 2 || d == 0

-- ex4
successProb :: Battlefield -> Rand StdGen Double
successProb b = fmap ( (/ 1000) . fromIntegral . length . filter attackersWin) res
  where res = replicateM 1000 (invade b)
        attackersWin (Battlefield _ d) = d == 0
