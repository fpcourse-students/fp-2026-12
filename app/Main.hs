{-# LANGUAGE OverloadedStrings #-}

module Main where

import Control.Monad.IO.Class (liftIO)
import DataAccess.Example (User (..), exampleMain)
import DataAccess.Prelude qualified as DA
import Level2
import System.Environment (getArgs)

main :: IO ()
main = getArgs >>= \case
  ["orm"] -> exampleMain
  ["orm-edit"] -> DA.runSqlAction ":memory:" do
    DA.create (DA.schema @User)
    user <- registerUser "Andrey"
    ilya <- registerUser "Ilya"
    update (user { userName = "Penguin!" })
    updated <- findBy [UserId .==. userId user]
    liftIO $ print updated
    delete (DA.schema @User) ["id" DA..== userId ilya]
    remaining <- DA.find @User []
    liftIO $ print remaining
  _ -> mainCalc >>= either putStrLn print
