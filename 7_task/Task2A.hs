module Task2A where

-- Задача 2А. Бесконечный список всех двумерных точек
-- с целочисленными координатами.
-- Перечисление по слоям: max(|x|, |y|) = 0, 1, 2, ...

allIntegerPoints :: [(Integer, Integer)]
allIntegerPoints = (0, 0) : concat [layer n | n <- [1..]]
  where
    layer n =
      [ (x, y)
      | x <- [-n .. n]
      , y <- [-n .. n]
      , max (abs x) (abs y) == n
      ]
