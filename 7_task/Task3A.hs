module Task3A where

-- Задача 3А. Бесконечный список приближений обыкновенной дроби
-- nom / den, округлённых до k знаков после запятой (k = 1, 2, 3, ...).

fractionApproximations :: Integer -> Integer -> [Double]
fractionApproximations nom den =
  [ fromIntegral (round (nomF * (10 ^ k) / denF)) / (10 ^ k)
  | k <- [1 ..]
  ]
  where
    nomF = fromIntegral nom :: Double
    denF = fromIntegral den :: Double
