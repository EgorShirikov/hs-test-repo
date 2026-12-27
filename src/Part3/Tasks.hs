module Part3.Tasks where

import Data.Char (digitToInt)
import Data.List (maximumBy)
import Data.Ord (comparing)

finc :: (Int -> a) -> Int -> [a]
finc f n = map f [n..]

ff :: (a -> a) -> a -> [a]
ff f x = x : ff f (f x)

mostFreq :: [Int] -> Int
mostFreq [] = error "mostFreq: empty list"
mostFreq numbers = fst (maximumBy (comparing snd) counts)
    where
        digits = concatMap (map digitToInt . show . abs . toInteger) numbers
        counts = [(d, length (filter (== d) digits)) | d <- [0..9]]

uniq :: Eq a => [a] -> [a]
uniq [] = []
uniq (x:xs) = x : uniq (filter (/= x) xs)

grokBy :: Eq k => (a -> k) -> [a] -> [(k, [a])]
grokBy _ [] = []
grokBy f (x:xs) = (key, x : matching) : grokBy f rest
    where
        key = f x
        (matching, rest) = partitionByKey xs
        partitionByKey [] = ([], [])
        partitionByKey (y:ys) =
            let (same, different) = partitionByKey ys
            in if f y == key then (y:same, different) else (same, y:different)
