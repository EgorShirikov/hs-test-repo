module Part4.Tasks where

data ReverseList a = REmpty | (ReverseList a) :< a
infixl 5 :<

rlistToList :: ReverseList a -> [a]
rlistToList lst = reverse (reversed lst)
    where
        reversed REmpty = []
        reversed (prefix :< lastValue) = lastValue : reversed prefix

listToRlist :: [a] -> ReverseList a
listToRlist = foldl (:<) REmpty

instance Show a => Show (ReverseList a) where
    showsPrec _ xs = showChar '[' . elements xs . showChar ']'
        where
            elements REmpty = id
            elements (REmpty :< x) = shows x
            elements (prefix :< x) = elements prefix . showChar ',' . shows x

instance Eq a => Eq (ReverseList a) where
    REmpty == REmpty = True
    (xs :< x) == (ys :< y) = x == y && xs == ys
    _ == _ = False

instance Semigroup (ReverseList a) where
    xs <> REmpty = xs
    xs <> (ys :< y) = (xs <> ys) :< y

instance Monoid (ReverseList a) where
    mempty = REmpty

instance Functor ReverseList where
    fmap _ REmpty = REmpty
    fmap f (xs :< x) = fmap f xs :< f x

instance Applicative ReverseList where
    pure x = REmpty :< x
    REmpty <*> _ = REmpty
    (fs :< f) <*> xs = (fs <*> xs) <> fmap f xs

instance Monad ReverseList where
    REmpty >>= _ = REmpty
    (xs :< x) >>= f = (xs >>= f) <> f x
