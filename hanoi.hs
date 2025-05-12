type Peg = String
type Move = (Peg, Peg)
hanoi :: Integer -> Peg -> Peg -> Peg -> [Move]

hanoi numPegs source target spare
  | numPegs < 0 = [("error", "error")]
  | numPegs == 0 = []
  | otherwise = hanoi (numPegs-1) source spare target ++ [(source, target)] ++ hanoi (numPegs-1) spare target source


main = do
  print (hanoi 1 "a" "b" "c")
  print (hanoi 2 "a" "b" "c")
  print (hanoi 3 "a" "c" "b")
  print (hanoi 4 "a" "c" "b")