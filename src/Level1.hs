-- | Трансформеры монад.
module Level1 where

import Control.Monad (ap, when)
import Control.Monad.Except
import Control.Monad.State.Strict
import Control.Monad.Trans.Class
import Data.Functor.Identity
import MetaUtils (todo, todoImpl)


-- 1.1. Полный результат вычисления.
--
-- Запишите значение runState (runExceptT checkpoint) 0.
-- Что успело произойти со счётчиком к моменту возврата?

checkpoint :: ExceptT String (State Int) ()
checkpoint = do
  modify (+ 2)
  _ <- throwError "stop"
  modify (+ 10)

prediction :: (Either String (), Int)
prediction = todo "prediction"


-- 1.2. Сумма дерева с ограничением.
--
-- Обходите дерево в глубину: сначала сама вершина, затем левое и правое
-- поддеревья. Leaf тоже считается посещением, его вклад в сумму равен нулю.
-- Посчитав (limit + 1)-е посещение, сразу верните TooBigTreeError.
-- Можно считать, что limit >= 0.
--
-- Укажите в сигнатуре sumTree необходимые ограничения и напишите обход.
-- Затем выберите стек из стандартных монад и запустите вычисление со счётчиком 0.
-- Даже при ошибке вызывающий код получает число состоявшихся посещений.
-- sumTreeDelimited 3 (Node Leaf 7 Leaf) ~> (Right 7, 3)
-- sumTreeDelimited 1 (Node Leaf 7 Leaf) ~> (Left TooBigTreeError, 2)

data TooBigTreeError = TooBigTreeError
  deriving (Eq, Show)

data Tree a = Leaf | Node (Tree a) a (Tree a)
  deriving (Eq, Show)

sumTree :: Monad m => Int -> Tree Integer -> m Integer
sumTree = todo "sumTree"

sumTreeDelimited :: Int -> Tree Integer -> (Either TooBigTreeError Integer, Int)
sumTreeDelimited = todo "sumTreeDelimited"


-- 1.3. Слой ошибок.
--
-- EitherT e m a описывает действие m, которое возвращает ошибку или результат.
-- При m = Identity остаётся обычный Either. Реализуйте Monad и MonadTrans.
-- После ошибки продолжение пропускается. lift выполняет внутреннее действие
-- и передаёт его результат следующему шагу как успешное значение.

newtype EitherT e m a = EitherT { runEitherT :: m (Either e a) }
  deriving stock Functor

toT :: Either e a -> EitherT e Identity a
toT = EitherT . Identity

fromT :: EitherT e Identity a -> Either e a
fromT = runIdentity . runEitherT

instance Monad m => Applicative (EitherT e m) where
  pure = EitherT . pure . Right
  (<*>) = ap

instance Monad m => Monad (EitherT e m) where
  (>>=) = todo "EitherT.>>="

todoImpl ''MonadTrans ''EitherT
