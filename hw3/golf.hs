{-# OPTIONS_GHC -Wall #-}
module Golf where
import Data.Map.Lazy (fromListWith, toList)

-- | \$j$
skips :: [a] -> [[a]]
skips list = case list of
  [] -> []
  [x] -> [[x]]
  x : _ -> fst (foldl (\(a, b) xs -> (combine b xs a, b + 1)) ([[x]], 1) list)

occurence :: Int -> a -> [[a]]
occurence currIndex a = map (\x -> ([a | mod currIndex x == 0])) [1 .. currIndex - 1]

combine :: Int -> a -> [[a]] -> [[a]]
combine currIndex a list1 = zipWith (++) list1 (occurence currIndex a) ++ [[a]]

betterSkip :: [a] -> [[a]]
betterSkip xs = [everyNth n xs | n <- [1 .. length xs]]
  where
    everyNth n xss = [x | (x, i) <- zip xss [1 ..], i `mod` n == 0]

-- explicit recursive soln, skips one window when maxima is found
localMaxima :: [Integer] -> [Integer]
localMaxima list = case list of
  a : b : c : xs -> if a < b && b > c then b : localMaxima (b : c : xs) else localMaxima (b : c : xs)
  _ -> []

-- list comprehesion, zip3 creates sliding window of 3 elements
altMax :: [Integer] -> [Integer]
altMax list = [b | (a, b, c) <- zip3 list (drop 1 list) (drop 2 list), a < b && c < b]


frequency :: [Integer] -> [Integer]
frequency xs = map snd (toList $ fromListWith (+) ([(c, 1) | c <- xs] ++ [(c, 0) | c <- [0..9]]))
graph :: Integer -> [Integer] -> String
graph maxFreq freq
  | maxFreq <= 0 = ""
  | otherwise = unlines [drawLine n freq | n <- [maxFreq, maxFreq - 1 .. 1]]
      where drawLine n = map (\b -> if b >= n then '*' else ' ')

histogram :: [Integer] -> String
histogram l = graph (maximum $ frequency l) (frequency l) ++ "==========\n0123456789\n"