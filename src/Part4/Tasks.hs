module Part4.Tasks where

import Util(notImplementedYet)
import GHC.Arr (accum)
import Data.Semigroup (Semigroup)

-- Перевёрнутый связный список -- хранит ссылку не на последующию, а на предыдущую ячейку
data ReverseList a = REmpty | (ReverseList a) :< a
infixl 5 :<

-- Функция-пример, делает из перевёрнутого списка обычный список
-- Использовать rlistToList в реализации классов запрещено =)
rlistToList :: ReverseList a -> [a]
rlistToList lst =
    reverse (reversed lst)
    where reversed REmpty = []
          reversed (init :< last) = last : reversed init

-- Реализуйте обратное преобразование
listToRlist :: [a] -> ReverseList a 
listToRlist lst = collect lst REmpty
    where 
        collect [] acc = acc
        collect (x : xs) acc = collect xs (acc :< x)

-- Реализуйте все представленные ниже классы (см. тесты)
-- instance Show (ReverseList a) where
--     showsPrec = notImplementedYet
--     show = notImplementedYet  
instance Show a => Show (ReverseList a) where
  -- show обычно определяется через showsPrec, но можно написать явно
  show xs = showsPrec 0 xs ""

  -- p (prec) нам тут почти не нужен, потому что мы печатаем в формате списка
  showsPrec _ xs = showString "[" . concatRev xs . showString "]"
    where
      concatRev REmpty        = id
      concatRev (REmpty :< x) = shows x
      concatRev (head :< x)   = concatRev head . showChar ',' . shows x

instance Eq a => Eq (ReverseList a) where
  (==) listA listB = compareImpl listA listB
    where
      compareImpl REmpty REmpty = True
      compareImpl _ REmpty = False
      compareImpl REmpty _ = False
      compareImpl (headA :< a) (headB :< b)
        | a == b = compareImpl headA headB
        | otherwise = False
      

instance Semigroup (ReverseList a) where
  (<>) first REmpty = first
  (<>) first (head :< a) = (first <> head) :< a

instance Monoid (ReverseList a) where
  mempty = REmpty
  
instance Functor ReverseList where
  fmap f REmpty = REmpty
  fmap f (head :< a) = fmap f head :< f a

instance Applicative ReverseList where
  pure x = REmpty :< x

  (<*>) REmpty _ = REmpty
  (<*>) _ REmpty = REmpty 
  (<*>) (headF :< f) list = (headF <*> list) <> fmap f list

instance Monad ReverseList where
  return x = REmpty :< x

  (>>=) REmpty _ = REmpty
  (>>=) (xs :< x) f = (xs >>= f) <> f x

  
