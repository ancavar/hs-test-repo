module Part3.Tasks where

import Util (notImplementedYet)

-- Функция finc принимает на вход функцию f и число n и возвращает список чисел [f(n), f(n + 1), ...]
finc :: (Int -> a) -> Int -> [a]
finc f = map f . iterate (+ 1)

-- Функция ff принимает на вход функцию f и элемент x и возвращает список [x, f(x), f(f(x)), f(f(f(x))) ...]
ff :: (a -> a) -> a -> [a]
ff f x = x : (ff f $ f x)

-- Дан список чисел. Вернуть самую часто встречающуюся *цифру* в этих числах (если таковых несколько -- вернуть любую)
mostFreq :: [Int] -> Int
mostFreq lst = snd (maximum (map countDigit [0 .. 9]))
  where
    digits = concatMap toDigits lst
    toDigits n = helper n
      where
        helper x
          | x < 10 = [x]
          | otherwise = (x `mod` 10) : helper (x `div` 10)
    countDigit d = (length (filter (== d) digits), d)

-- Дан список lst. Вернуть список элементов из lst без повторений, порядок может быть произвольным.
uniq :: (Eq a) => [a] -> [a]
uniq lst = helper lst []
  where
    helper [] seen = seen
    helper (x : xs) seen
      | search seen x = helper xs seen
      | otherwise = helper xs (x : seen)

    search [] _ = False
    search (y : ys) x = x == y || search ys x

-- Функция grokBy принимает на вход список Lst и функцию F и каждому возможному
-- значению результата применения F к элементам Lst ставит в соответствие список элементов Lst,
-- приводящих к этому результату. Результат следует представить в виде списка пар.
grokBy :: (Eq k) => (a -> k) -> [a] -> [(k, [a])]
grokBy f l = (map (\res -> (res, filter (\x -> f x == res) l)) . uniq . map f) l
