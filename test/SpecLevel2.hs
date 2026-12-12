{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module SpecLevel2 where

import Control.Monad (void)
import Control.Monad.Except
import Control.Monad.State.Strict
import Data.Functor.Identity
import Data.Int
import Data.Text (Text)
import DataAccess.Example (User (..))
import DataAccess.Prelude qualified as DB
import Database.SQLite.Simple qualified as Sql
import Level1
import Level2
import System.Environment (withArgs)
import Test.Prelude

-- Две записи с одинаковой первой или второй частью ключа различны.
data Stock = Stock Int Int Text
  deriving stock (Eq, Show, Generic)
  deriving anyclass (Sql.ToRow, Sql.FromRow)

instance DB.ToSchema Stock where
  schema = DB.table "stock" $
       DB.column "shop" (DB.pk DB.integer)
    <> DB.column "item" (DB.pk DB.integer)
    <> DB.column "label" DB.text

data instance Field Stock a where
  StockLabel :: Field Stock Text

instance HasFields Stock where
  fieldName StockLabel = "label"

withUsers :: DB.SqlAction a -> IO a
withUsers action = DB.runSqlAction ":memory:" do
  DB.create (DB.schema @User)
  action

tests :: NamedTests
tests = nameTests 2
  [ TestCase do
      (first, second, rows) <- withUsers do
        first <- registerUser "Alice"
        second <- registerUser "O'Neil"
        rows <- DB.find @User ["name" DB..== ("O'Neil" :: Text)]
        pure (first, second, rows)
      assertEqual "новая строка доступна по ключу" [second] rows
      assertEqual "имя сохраняется" "Alice" (userName first)
      assertBool "выданы разные ключи" (userId first /= userId second)
  , TestList
      [ TestCase do
          let props = nullable (DB.unique DB.text)
          assertBool "уникальность сохранена" (DB.attrIsUnique props)
          assertEqual "тип сохранён" DB.SqlText (DB.attrPropsTag props)
          assertBool "столбец становится nullable" (DB.attrIsNullable props)
      , TestCase do
          rows <- DB.runSqlAction ":memory:" do
            let notes = DB.table "notes" (DB.column "body" (nullable DB.text))
            DB.create notes
            DB.executeAction "INSERT INTO notes VALUES (?)" (Sql.Only (Nothing :: Maybe Text))
            DB.queryAction_ "SELECT body FROM notes"
          assertEqual "SQL NULL читается как Nothing" [Sql.Only (Nothing :: Maybe Text)] rows
      ]
  , TestCase do
      rows <- DB.runSqlAction ":memory:" do
        DB.create (DB.schema @Stock)
        mapM_ DB.insert [Stock 1 1 "a", Stock 1 2 "b", Stock 2 1 "c"]
        update (Stock 1 1 "A's")
        DB.queryAction_ "SELECT * FROM stock ORDER BY shop, item"
      assertEqual "обновлена ровно строка с полным ключом"
        [Stock 1 1 "A's", Stock 1 2 "b", Stock 2 1 "c"] rows
  , TestCase do
      (survivors, empty, firstKey) <- withUsers do
        a <- DB.insert (User DB.auto "A")
        void $ DB.insert (User DB.auto "B's")
        delete (DB.schema @User) ["id" DB..>= a, "name" DB..== ("B's" :: Text)]
        afterOne <- DB.find @User []
        delete (DB.schema @User) []
        afterAll <- DB.find @User []
        pure (map userId afterOne, afterAll, a)
      assertEqual "все условия соединяются по AND" [firstKey] survivors
      assertEqual "пустой фильтр удаляет всё" [] empty
  , TestList
      [ TestCase do
          rows <- withUsers do
            n <- DB.insert (User DB.auto "Ada")
            void $ DB.insert (User DB.auto "Eve")
            findBy [UserId .==. n, UserName .==. "Ada"]
          assertEqual "поле записи и значение" ["Ada"] (map userName rows)
      , TestCase do
          rows <- DB.runSqlAction ":memory:" do
            DB.create (DB.schema @Stock)
            mapM_ DB.insert [Stock 1 1 "a", Stock 2 1 "b"]
            findBy [StockLabel .==. "b"]
          assertEqual "ещё один тип таблицы" [Stock 2 1 "b"] rows
      ]
  , TestList $
      [ TestCase $ assertEqual "перехватывается ошибка" (Right 4 :: Either String Int) $
          fromT (throwError "oops" `catchError` (pure . length))
      , TestCase $ assertEqual "успех пропускает обработчик" (Right 3 :: Either String Int) $
          fromT (pure 3 `catchError` error "лишний обработчик")
      ] ++ map calc
        [ ([], Left "Input error: at least one number expected")
        , (["23"], Right 23)
        , (["30", "5", "2"], Right 3)
        , (["30", "bad"], Left "Input error: bad is invalid number")
        , (["30", "0"], Left "Eval error: Division by zero!")
        ]
  , TestList
      [ TestCase $ assertEqual "get/put работают во внутренней монаде" (Right 8 :: Either String Int, 9 :: Int) $
          flip runState 0 $ runEitherT do
            put (8 :: Int)
            x <- get
            put (x + 1)
            pure x
      , TestCase $ assertEqual "успех на своём EitherT" (Right 7, 3) $
          sumTreeCustom 3 (Node Leaf 7 Leaf)
      , TestCase $ assertEqual "состояние при ошибке" (Left TooBigTreeError, 2) $
          sumTreeCustom 1 (Node Leaf 7 Leaf)
      ]
  ]
  where
    calc (args, expected) = TestCase $
      withArgs args mainCalc >>= assertEqual (show args) expected
