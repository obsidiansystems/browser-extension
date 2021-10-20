module Main where

import Control.Monad.IO.Class
import Reflex.Dom.Core
import qualified JS.Extras.Object as Obj
import Web.Browser.Extension.Message
import qualified Data.Text as T

main :: IO ()
main = mainWidget $ do
  e <- button $ T.pack "asdf"
  msg <- liftIO $ Obj.singleton "testK" "testV"
  performEvent_ $ ffor e $ \_ -> liftIO $ sendMessage msg >> pure ()
