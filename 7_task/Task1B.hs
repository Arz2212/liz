module Task1B where

-- Задача 1Б. Бесконечный список частичных сумм гармонического ряда.
-- Элемент с номером n: f_n = sum_{i=1}^{n} 1/i

harmonicSeries :: [Double]
harmonicSeries = scanl1 (+) [1 / fromIntegral i | i <- [1..]]
