{-# LANGUAGE FlexibleContexts #-}

module GoPro.Commands.Config (
  runListConfig, runGetConfig, runSetConfig
  ) where

import           Control.Monad       ((>=>))
import           Data.Foldable       (traverse_)
import           Data.Text           (Text)
import qualified Data.Text.IO        as TIO
import           Effectful

import           GoPro.Config.Effect
import           GoPro.DB

runListConfig :: (IOE :> es, ConfigFX :> es) => Eff es ()
runListConfig = traverse_ (\k -> configItem k >>= \v -> traverse_ (liftIO . TIO.putStr) [optionStr k, " = ", v, "\n"]) [minBound..]

runGetConfig :: (IOE :> es, ConfigFX :> es) => ConfigOption -> Eff es ()
runGetConfig = configItem >=> liftIO . TIO.putStrLn

runSetConfig :: (ConfigFX :> es) => ConfigOption -> Text -> Eff es ()
runSetConfig = configSet
