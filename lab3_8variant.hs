data Tree = Empty | Leaf Integer | Branch Tree Tree
    deriving (Show, Eq)

-- Join two trees without creating empty branches.
join :: Tree -> Tree -> Tree
join Empty right = right
join left Empty = left
join left right = Branch left right

-- Extract the first element and the remaining tree.
uncons :: Tree -> Maybe (Integer, Tree)
uncons Empty = Nothing
uncons (Leaf x) = Just (x, Empty)
uncons (Branch left right) =
    case uncons left of
        Nothing -> uncons right
        Just (x, rest) -> Just (x, join rest right)

-- 1. Swap neighbouring elements at odd and even positions.
swapPairs :: Tree -> Tree
swapPairs tree =
    case uncons tree of
        Nothing -> Empty
        Just (x, rest) ->
            case uncons rest of
                Nothing -> Leaf x
                Just (y, tailTree) ->
                    join (Branch (Leaf y) (Leaf x)) (swapPairs tailTree)

-- 2. Check that an element is absent.
notMember :: Integer -> Tree -> Bool
notMember _ Empty = True
notMember x (Leaf y) = x /= y
notMember x (Branch left right) =
    notMember x left && notMember x right

-- Создаем функцию count
countOccurrences :: Integer -> Tree -> Integer
countOccurrences _ Empty = 0
countOccurrences x (Leaf y)
    | x == y = 1
    | otherwise = 0
countOccurrences x (Branch left right) =
    countOccurrences x left + countOccurrences x right

-- 3. Keep only elements occurring exactly once in the original tree.
uniqueElements :: Tree -> Tree
uniqueElements original = keep original
  where
    keep Empty = Empty
    keep (Leaf x)
        | countOccurrences x original == 1 = Leaf x
        | otherwise = Empty
    keep (Branch left right) = join (keep left) (keep right)

-- 4. Calculate the length.
treeLength :: Tree -> Integer
treeLength Empty = 0
treeLength (Leaf _) = 1
treeLength (Branch left right) = treeLength left + treeLength right

-- 5. Find the minimum, if the tree is not empty.
treeMin :: Tree -> Maybe Integer
treeMin Empty = Nothing
treeMin (Leaf x) = Just x
treeMin (Branch left right) =
    case (treeMin left, treeMin right) of
        (Nothing, Nothing) -> Nothing
        (Just x, Nothing) -> Just x
        (Nothing, Just y) -> Just y
        (Just x, Just y) -> Just (min x y)

-- 6. Calculate the sum of elements.
treeSum :: Tree -> Integer
treeSum Empty = 0
treeSum (Leaf x) = x
treeSum (Branch left right) = treeSum left + treeSum right

-- 7. Find the greater of the two sums.
maxSum :: Tree -> Tree -> Integer
maxSum first second = max (treeSum first) (treeSum second)

-- Conversion only for displaying results in a familiar format.
toList :: Tree -> [Integer]
toList Empty = []
toList (Leaf x) = [x]
toList (Branch left right) = toList left ++ toList right

main :: IO ()
main = do
    let original = Branch
            (Branch (Leaf 4) (Leaf 7))
            (Branch (Branch (Leaf 2) (Leaf 4))
                    (Branch (Leaf 9) (Branch (Leaf 2) (Leaf 5))))
        newTree = uniqueElements original

    putStrLn ("Original: " ++ show (toList original))
    putStrLn ("1. Swapped: " ++ show (toList (swapPairs original)))
    putStrLn ("2. 6 is absent: " ++ show (notMember 6 original))
    putStrLn ("   4 is absent: " ++ show (notMember 4 original))
    putStrLn ("3. New list: " ++ show (toList newTree))
    putStrLn ("4. Length: " ++ show (treeLength newTree))
    case treeMin newTree of
        Nothing -> putStrLn "5. Minimum: undefined (empty tree)"
        Just x -> putStrLn ("5. Minimum: " ++ show x)
    putStrLn ("6. Original sum: " ++ show (treeSum original))
    putStrLn ("   New sum: " ++ show (treeSum newTree))
    putStrLn ("7. Maximum sum: " ++ show (maxSum original newTree))
