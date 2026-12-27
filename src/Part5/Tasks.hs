module Part5.Tasks where

myFoldl :: (b -> a -> b) -> b -> [a] -> b
myFoldl _ acc [] = acc
myFoldl f acc (x:xs) = myFoldl f (f acc x) xs

myFoldr :: (a -> b -> b) -> b -> [a] -> b
myFoldr _ acc [] = acc
myFoldr f acc (x:xs) = f x (myFoldr f acc xs)

myMap :: (a -> b) -> [a] -> [b]
myMap f = myFoldr (\x xs -> f x : xs) []

myConcatMap :: (a -> [b]) -> [a] -> [b]
myConcatMap f = myFoldr (\x xs -> myFoldr (:) xs (f x)) []

myConcat :: [[a]] -> [a]
myConcat = myFoldr (\xs rest -> myFoldr (:) rest xs) []

myReverse :: [a] -> [a]
myReverse = myFoldl (flip (:)) []

myFilter :: (a -> Bool) -> [a] -> [a]
myFilter p = myFoldr (\x xs -> if p x then x:xs else xs) []

myPartition :: (a -> Bool) -> [a] -> ([a], [a])
myPartition p = myFoldr step ([], [])
    where
        step x ~(yes, no)
            | p x = (x:yes, no)
            | otherwise = (yes, x:no)
