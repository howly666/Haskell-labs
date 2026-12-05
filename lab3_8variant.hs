data Tree = Empty | Leaf Integer | Branch Tree Tree
    deriving (Show, Eq)

join :: Tree -> Tree -> Tree
join Empty right = right
join left Empty = left
join left right = Branch left right

uncons :: Tree -> Maybe (Integer, Tree)
uncons Empty = Nothing
uncons (Leaf x) = Just (x, Empty)
uncons (Branch left right) =
    case uncons left of
        Nothing -> uncons right
        Just (x, rest) -> Just (x, join rest right)

swapPairs :: Tree -> Tree
swapPairs tree =
    case uncons tree of
        Nothing -> Empty
        Just (x, rest) ->
            case uncons rest of
                Nothing -> Leaf x
                Just (y, tailTree) ->
                    join (Branch (Leaf y) (Leaf x)) (swapPairs tailTree)

notMember :: Integer -> Tree -> Bool
notMember _ Empty = True
notMember x (Leaf y) = x /= y
notMember x (Branch left right) =
    notMember x left && notMember x right

countOccurrences :: Integer -> Tree -> Integer
countOccurrences _ Empty = 0
countOccurrences x (Leaf y)
    | x == y = 1
    | otherwise = 0
countOccurrences x (Branch left right) =
    countOccurrences x left + countOccurrences x right

uniqueElements :: Tree -> Tree
uniqueElements original = keep original
  where
    keep Empty = Empty
    keep (Leaf x)
        | countOccurrences x original == 1 = Leaf x
        | otherwise = Empty
    keep (Branch left right) = join (keep left) (keep right)

treeLength :: Tree -> Integer
treeLength Empty = 0
treeLength (Leaf _) = 1
treeLength (Branch left right) = treeLength left + treeLength right

treeMin :: Tree -> Maybe Integer
treeMin Empty = Nothing
treeMin (Leaf x) = Just x
treeMin (Branch left right) =
    case (treeMin left, treeMin right) of
        (Nothing, Nothing) -> Nothing
        (Just x, Nothing) -> Just x
        (Nothing, Just y) -> Just y
        (Just x, Just y) -> Just (min x y)

treeSum :: Tree -> Integer
treeSum Empty = 0
treeSum (Leaf x) = x
treeSum (Branch left right) = treeSum left + treeSum right

maxSum :: Tree -> Tree -> Integer
maxSum first second = max (treeSum first) (treeSum second)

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
