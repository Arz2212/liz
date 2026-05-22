module Task4B where

-- Задача 4Б. Тип данных «многочлен с целыми коэффициентами»
-- с операциями сложения, умножения, дифференцирования и
-- взятия противоположного элемента.
--
-- Многочлен a0 + a1*x + a2*x^2 + ... представляется списком [a0, a1, a2, ...]

newtype Polynomial = Poly {coeffs :: [Integer]}
  deriving (Show, Eq)

-- Удаление старших нулевых коэффициентов
normalize :: Polynomial -> Polynomial
normalize (Poly cs) = Poly (reverse (dropWhile (== 0) (reverse cs)))

-- Нулевой многочлен
zeroPoly :: Polynomial
zeroPoly = Poly []

-- Степень многочлена; степень нулевого = -1
degree :: Polynomial -> Int
degree (Poly []) = -1
degree (Poly cs) = length cs - 1

-- Сложение
addPoly :: Polynomial -> Polynomial -> Polynomial
addPoly (Poly a) (Poly b) =
  normalize $ Poly (zipWithPad (+) a b)
  where
    zipWithPad f xs ys =
      let n = max (length xs) (length ys)
       in [f (safeIdx xs i) (safeIdx ys i) | i <- [0 .. n - 1]]
    safeIdx arr i
      | i < length arr = arr !! i
      | otherwise = 0

-- Противоположный элемент
negatePoly :: Polynomial -> Polynomial
negatePoly (Poly cs) = Poly (map negate cs)

-- Умножение (свёртка)
mulPoly :: Polynomial -> Polynomial -> Polynomial
mulPoly (Poly a) (Poly b) = normalize $ Poly (conv a b)
  where
    conv [] _ = []
    conv _ [] = []
    conv xs ys =
      let n = length xs + length ys - 1
       in [sum [safeIdx xs i * safeIdx ys (k - i) | i <- [0 .. k]] | k <- [0 .. n - 1]]
    safeIdx arr i
      | i < length arr = arr !! i
      | otherwise = 0

-- Дифференцирование: d/dx (sum a_k x^k) = sum k*a_k x^{k-1}
differentiate :: Polynomial -> Polynomial
differentiate (Poly []) = Poly []
differentiate (Poly (_ : cs)) =
  normalize $ Poly [fromIntegral i * c | (i, c) <- zip [1 :: Int ..] cs]
