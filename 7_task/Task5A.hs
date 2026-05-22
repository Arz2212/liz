module Task5A where

-- Задача 5А. Тип данных «конечное поле заданного константой
-- порядка q» с операциями сложения, умножения, взятия
-- противоположного и обратного элементов.
--
-- Порядок q — простое число. Элементы: целые числа 0 .. q-1.

data FF = FF {ffValue :: Integer, ffOrder :: Integer}
  deriving (Show)

instance Eq FF where
  FF v1 _ == FF v2 _ = v1 == v2

-- Умный конструктор: приводит значение по модулю q
mkFF :: Integer -> Integer -> FF
mkFF q v = FF (v `mod` q) q

-- Нулевой элемент
zeroFF :: Integer -> FF
zeroFF q = FF 0 q

-- Единичный элемент
oneFF :: Integer -> FF
oneFF q = FF 1 q

-- Сложение
addFF :: FF -> FF -> FF
addFF (FF a qa) (FF b qb)
  | qa /= qb  = error "addFF: разный порядок полей"
  | otherwise = FF ((a + b) `mod` qa) qa

-- Противоположный элемент
negFF :: FF -> FF
negFF (FF a q) = FF ((-a) `mod` q) q

-- Умножение
mulFF :: FF -> FF -> FF
mulFF (FF a qa) (FF b qb)
  | qa /= qb  = error "mulFF: разный порядок полей"
  | otherwise = FF ((a * b) `mod` qa) qa

-- Обратный элемент (расширенный алгоритм Евклида)
invFF :: FF -> FF
invFF (FF 0 q) = error "invFF: ноль не имеет обратного"
invFF (FF a q) = FF (modInverse a q) q
  where
    modInverse a' m =
      let (g, x, _) = extendedGcd a' m
       in if g /= 1
            then error "invFF: элемент необратим (порядок должен быть простым)"
            else x `mod` m

-- Расширенный алгоритм Евклида: gcd(a,b) = a*x + b*y
extendedGcd :: Integer -> Integer -> (Integer, Integer, Integer)
extendedGcd a 0 = (a, 1, 0)
extendedGcd a b =
  let (g, x1, y1) = extendedGcd b (a `mod` b)
   in (g, y1, x1 - (a `div` b) * y1)
