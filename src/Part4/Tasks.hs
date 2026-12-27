module Part4.Tasks where

-- Перевёрнутый связный список -- хранит ссылку не на последующию, а на предыдущую ячейку
data ReverseList a = REmpty | (ReverseList a) :< a

infixl 5 :<

-- Функция-пример, делает из перевёрнутого списка обычный список
-- Использовать rlistToList в реализации классов запрещено =)
rlistToList :: ReverseList a -> [a]
rlistToList lst =
  reverse (reversed lst)
  where
    reversed REmpty = []
    reversed (init :< last) = last : reversed init

-- Реализуйте обратное преобразование
listToRlist :: [a] -> ReverseList a
listToRlist lst = reversed lst id
  where
    reversed [] cont = cont REmpty
    reversed (hd : tl) cont = reversed tl (\k -> cont k :< hd)

-- Реализуйте все представленные ниже классы (см. тесты)
instance (Show a) => Show (ReverseList a) where
  show xs = '[' : helper xs "]"
    where
      helper REmpty suffix = suffix
      helper (REmpty :< hd) suffix = show hd ++ suffix
      helper (tl :< hd) suffix = helper tl (',' : (show hd ++ suffix))

instance (Eq a) => Eq (ReverseList a) where
  REmpty == REmpty = True
  (xs :< x) == (ys :< y) = x == y && xs == ys
  _ == _ = False

  x /= y = not (x == y)

instance Semigroup (ReverseList a) where
  rl1 <> REmpty = rl1
  rl1 <> (rl2 :< y) = (rl1 <> rl2) :< y

instance Monoid (ReverseList a) where
  mempty = REmpty

instance Functor ReverseList where
  fmap f REmpty = mempty
  fmap f (tl :< hd) = fmap f tl :< f hd

instance Applicative ReverseList where
  pure x = mempty :< x
  REmpty <*> _ = REmpty
  (tl :< hd) <*> xs = (tl <*> xs) <> fmap hd xs

instance Monad ReverseList where
  rlst >>= f = flatten (fmap f rlst)
    where
      flatten REmpty = REmpty
      flatten (tl :< hd) = flatten tl <> hd
