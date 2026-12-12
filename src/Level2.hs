{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Язык запросов к SQLite и интерпретация ошибок.
module Level2
  ( registerUser, nullable, update, delete
  , Field (..), HasFields (..), Filter, named, (.==.), findBy
  , safeDiv, mainCalc, sumTreeCustom
  ) where

import Control.Monad (foldM, when)
import Control.Monad.Except
import Control.Monad.State.Strict
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import DataAccess.Attribute
import DataAccess.Example (User (..))
import DataAccess.Queries qualified as DB
import DataAccess.QueryExpr
import DataAccess.Schema
import DataAccess.SqlAction
import DataAccess.SqlGen
import DataAccess.Utils
import Database.SQLite.Simple qualified as Sql
import Database.SQLite.Simple.ToField qualified as Sql
import Level1
import MetaUtils (todo)
import System.Environment (getArgs)
import Text.Read (readMaybe)


-- 2.1. Пользователь приложения.
--
-- Запустите пример «make run ARGS=orm». Соединение с SQLite предоставляет
-- SqlAction. В уже созданной таблице сохраните пользователя с данным именем,
-- получите выданный базой ключ и прочитайте по нему сохранённую запись.
-- Пример из DataAccess.Example показывает создание таблицы и базовые запросы.

registerUser :: Text -> SqlAction User
registerUser = todo ("registerUser" :: String)


-- 2.2. Поле, в котором допустим NULL.
--
-- У столбца есть тип, признаки первичного ключа, уникальности и допустимости
-- NULL. Допишите модификатор настроек столбца. Генератор DataAccess.SqlGen
-- уже использует этот признак при построении CREATE TABLE.

nullable :: AttrProps -> AttrProps
nullable = todo ("nullable" :: String)


-- 2.3. Обновление по первичному ключу.
--
-- Обновите все поля записи, кроме ключевых. Первичный ключ может состоять
-- из нескольких столбцов: строка должна совпасть по каждому. Значения
-- передавайте параметрами SQLite. Схема в этой задаче имеет хотя бы один
-- ключевой и один изменяемый столбец. См. DB.insert и пример DB.drop.

update :: forall row. ToSchema row => row -> SqlAction ()
update = todo ("update" :: String)


-- 2.4. Удаление по условиям.
--
-- Удалите строки таблицы, удовлетворяющие всем условиям. Пустой список
-- условий выбирает все строки. Значения передавайте параметрами, как в DB.find.

delete :: Schema row -> [QueryParamExpr] -> SqlAction ()
delete = todo ("delete" :: String)


-- 2.5. Поля с типами.
--
-- У User есть два поля: UserId :: Field User Int64 и UserName :: Field User Text.
-- Прочитайте объявление Field ниже. Напишите равенство поля и значения
-- и поиск по таким условиям для любой таблицы с экземпляром HasFields.
-- Например, findBy [UserName .==. "Ilya"] читает [User]. Значение 42 у
-- UserName или поле другой таблицы в этом запросе должны отвергаться GHC.

data family Field row a

class ToSchema row => HasFields row where
  fieldName :: Field row a -> Text

data instance Field User a where
  UserId :: Field User Int64
  UserName :: Field User Text

instance HasFields User where
  fieldName = \case
    UserId -> "id"
    UserName -> "name"

type role Filter nominal
newtype Filter row = Filter QueryParamExpr

-- Готовый фильтр для одного поля; обобщите его на любое поле и таблицу.
named :: Text -> Filter User
named name = Filter ("name" .== name)

infix 6 .==.
(.==.) :: (HasFields row, Sql.ToField a) => Field row a -> a -> Filter row
(.==.) = todo ("eq" :: String)

findBy :: HasFields row => [Filter row] -> SqlAction [row]
findBy = todo ("findBy" :: String)


-- 2.6. Ошибки и калькулятор.
--
-- Для своего EitherT реализуйте бросок и перехват ошибки. safeDiv уже
-- пользуется этим интерфейсом. В mainCalc прочитайте аргументы командной строки
-- и разделите первое число на последующие слева направо. Для пустого ввода
-- верните "Input error: at least one number expected", для плохого аргумента x —
-- "Input error: <x> is invalid number", для ошибки деления добавьте префикс
-- "Eval error: ". Запускайте EitherT один раз. Попробуйте make run ARGS="30 5 2".

instance Monad m => MonadError e (EitherT e m) where
  throwError = todo ("throwError" :: String)
  catchError = todo ("catchError" :: String)

safeDiv :: MonadError String m => Int -> Int -> m Int
safeDiv n d = do
  when (d == 0) (throwError "Division by zero!")
  pure (n `div` d)

mainCalc :: IO (Either String Int)
mainCalc = todo ("mainCalc" :: String)


-- 2.7. Неявный подъём состояния.
--
-- Проведите get и put через свой EitherT. Запустите sumTree из 1.2 на этом
-- трансформере. Результат, включая состояние в момент ошибки, должен совпасть
-- с sumTreeDelimited.

instance MonadState s m => MonadState s (EitherT e m) where
  get = todo ("get" :: String)
  put = todo ("put" :: String)

sumTreeCustom :: Int -> Tree Integer -> (Either TooBigTreeError Integer, Int)
sumTreeCustom = todo ("sumTreeCustom" :: String)
