import Data.Function (on)

multSecond :: (Char, Integer) -> (Char, Integer) -> Integer
multSecond par1 par2 = (g `on` h) par1 par2

g :: Integer -> Integer -> Integer
g x y = x * y

h :: (Char, Integer) -> Integer
h (_, num) = num

main :: IO ()
main = print (multSecond ('A', 2) ('B', 7))
