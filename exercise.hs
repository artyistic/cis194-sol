{-# OPTIONS_GHC -Wall #-}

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