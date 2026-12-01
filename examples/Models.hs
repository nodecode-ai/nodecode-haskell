{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import qualified Data.Text.IO as TIO
import Nodecode

main :: IO ()
main = do
  client <- newClient defaultConfig
  res <- listModels client
  case res of
    Left err -> do
      putStrLn ("Error: " ++ show err)
    Right ml ->
      mapM_ (\m -> TIO.putStrLn (modelId m)) (modelListData ml)
