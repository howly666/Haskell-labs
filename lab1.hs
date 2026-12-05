sumRec :: Integer -> Integer -> Integer -> (Integer, Integer)
sumRec x summ count
  | x == 0 = (summ, count)
  | otherwise = sumRec (x `div` 10) (summ + (x `mod` 10)) (count + 1)

sum'n'count :: Integer -> (Integer, Integer)
sum'n'count 0 = (0, 1)
sum'n'count x = sumRec (abs x) 0 0

main :: IO ()
main = print (sum'n'count (-39))