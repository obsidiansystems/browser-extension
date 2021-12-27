import Language.Javascript.JSaddle
import Reflex.Dom
import JS.Extras.Browser
import Web.Browser.Extension
import Web.Browser.Extension.Example
import Reflex.Host.Headless

main :: IO ()
main = runHeadlessApp $ do
  browser <- liftJSM getBrowser
  case browser of
    Nothing -> pure ()
    Just b -> runMyExtension b bg
  pure never
