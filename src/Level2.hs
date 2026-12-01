{-# OPTIONS_GHC -Wno-orphans #-}
-- | Домашка 6. Задачи к сессии. Ord дерева из уровня 1 — учебный orphan.
module Level2 where

import Data.Int (Int8)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Level1 (IntTree (..), StructEq (..))
import MetaUtils (todo, todoImpl)
import Text.Read (readMaybe)


-- 2.1. Порядок деревьев, согласованный с Eq из 1.2.
-- IntLeaf равен IntLeaf и меньше любого IntNode.
-- Узлы сравниваются лексикографически: левое поддерево, ВТОРАЯ компонента
-- пары, правое поддерево. Первая компонента пары по-прежнему игнорируется.
-- Выберите минимально необходимый набор методов. Законы Ord — лекция 6.

instance Ord IntTree where
  compare IntLeaf IntLeaf = EQ
  compare IntLeaf (IntNode _ _ _) = LT
  compare (IntNode _ _ _) IntLeaf = GT
  compare (IntNode l1 (_,y1) r1) (IntNode l2 (_,y2) r2) 
    | l1 /= l2 = compare l1 l2
    | y1 /= y2 = compare y1 y2
    | otherwise = compare r1 r2

-- 2.2. Циклический перебор.
-- Реализуйте класс типов CycleEnum. Обе его функции cycSucc и cycPred
-- ведут себя как succ и pred, но при достижении максимального и минимального
-- значений соответственно начинают сначала (то есть с минимального
-- и максимального соответственно).
-- Сделайте Bool представителем CycleEnum. Сделайте Int8 представителем CycleEnum.

class CycleEnum a where
  cycSucc :: a -> a
  cycPred :: a -> a

instance CycleEnum Bool where
  cycSucc x = not x
  cycPred x = not x

instance CycleEnum Int8 where
  cycSucc x = if x == maxBound then minBound else x + 1
  cycPred x = if x == minBound then maxBound else x - 1


-- 2.3. Обёртка для циклического перебора.
-- Для newtype-обёртки Cycling реализуйте CycleEnum при условии, что оборачиваемый
-- тип удовлетворяет минимальному набору ограничений.

newtype Cycling a = Cycling a
  deriving newtype (Eq, Show, Bounded, Enum)

instance (Eq a, Bounded a, Enum a) => CycleEnum (Cycling a) where
  cycSucc x = if x == maxBound then minBound else succ x
  cycPred x = if x == minBound then maxBound else pred x


-- 2.4. Печать строк матрицы.
-- Matrix хранит список непустых строк; равенство длин строк НЕ требуется.
-- Для пустого списка выведите "EMPTY". Иначе каждую строку покажите как
-- обычный список, разделяя строки одним '\n', без завершающего '\n'.
-- Пример: Matrix [1 :| [2], 3 :| [4]] -> "[1,2]\n[3,4]".
-- Напишите инстанс Show целиком, с необходимыми ограничениями.
-- Можно использовать NE.toList и List.intercalate.

newtype Matrix a = Matrix [NonEmpty a]
  deriving Eq

instance Show a => Show (Matrix a) where
  show matrix = case matrix of
    Matrix [] -> "EMPTY"
    Matrix elems -> List.intercalate "\n" $ map (show . NE.toList) elems

-- 2.5. Разберите показанную матрицу.
-- Для "EMPTY" верните Just (Matrix []). В остальных случаях каждая строка
-- входа должна целиком читаться как непустой список через readMaybe.
-- Если хотя бы одна строка не читается или пуста ([]), верните Nothing.
-- Пустая строка входа тоже ошибочна. Перевод строки в конце входа разрешён.
-- Закон: parseMatrix (show m) == Just m (для Int и Char).
-- Допишите parseRow; обвязка уже дана. Вспомните решение 1.3 из ДЗ 5.

parseMatrix :: Read a => String -> Maybe (Matrix a)
parseMatrix raw = case lines raw of
  [] -> Nothing
  ["EMPTY"] -> Just (Matrix [])
  rows -> fmap Matrix (parseRows rows)
  where
    parseRows :: Read b => [String] -> Maybe [NonEmpty b]
    parseRows [] = Just []
    parseRows (row : rest) = case parseRow row of
      Nothing -> Nothing
      Just parsedRow -> case parseRows rest of
        Nothing -> Nothing
        Just parsedRest -> Just (parsedRow : parsedRest)

    parseRow :: Read b => String -> Maybe (NonEmpty b)
    parseRow row = case readMaybe row of
      Nothing -> Nothing
      Just xs -> NE.nonEmpty xs


-- 2.6. Сравнение структуры пары.
-- Сделайте пару представителем StructEq из задачи 1.4.
-- Для пары (e, a) форма включает фиксированную первую компоненту e:
-- сравните её через Eq, а второй компонентой пренебрегите.
-- Напишите инстанс целиком, выбрав необходимые ограничения.

instance Eq e => StructEq ((,) e) where
  (==#) (l,_) (r,_) = l == r 

-- 2.7. Функтор внутри списка, функции и пары.
-- Преобразуется только a. Длина и порядок списка, окружение e и метка p
-- сохраняются. Напишите инстанс целиком, используя
-- стандартные инстансы этих структур.
-- deriving Functor вместо собственного инстанса использовать нельзя.
-- Подсказка: (->) e действует посткомпозицией, (,) p меняет второй компонент.

newtype PairReaderList e p a = PairReaderList
  { getPairReaderList :: [e -> (p, a)] }

instance Functor (PairReaderList e p) where
  fmap f (PairReaderList xs) = PairReaderList (map (fmap (fmap f)) xs)
