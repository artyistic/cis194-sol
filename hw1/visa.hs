toDigitsRev :: Integer -> [Integer]
toDigitsRev n
  | n <= 0 = []
  | otherwise = n `mod` 10 : toDigitsRev (n `div` 10)

toDigits :: Integer -> [Integer]
toDigits n
  | n <= 0 = []
  | otherwise = toDigits (n `div` 10) ++ [n `mod` 10]

reverseList :: [Integer] -> [Integer]
reverseList [] = []
reverseList [x] = [x]
reverseList (x : zs) = reverseList zs ++ [x]

doubleEveryOther :: [Integer] -> [Integer]
doubleEveryOther [] = []
doubleEveryOther [x] = [x]
doubleEveryOther (x : zs) = reverseList (double (reverseList (x : zs)))

double :: [Integer] -> [Integer]
double [] = []
double [x] = [x]
double [x, y] = x : [2 * y]
double (x : (y : zs)) = x : (2 * y) : double zs

sumDigits :: [Integer] -> Integer
sumDigits [] = 0
sumDigits [0] = 0
sumDigits [x] = x `mod` 10 + sumDigits [x `div` 10]
sumDigits (x : zs) = sumDigits (toDigits x) + sumDigits zs

validate :: Integer -> Bool
validate n
  | n <= 0 = False
  | otherwise = sumDigits (doubleEveryOther (toDigits n)) `mod` 10 == 0

main = do
  print (doubleEveryOther (toDigits 8765))
  print (doubleEveryOther (toDigits 123))
  print (toDigits 91)
  print (sumDigits [16, 7, 12, 5])
  print (validate 4400)