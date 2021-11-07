import Language.Javascript.JSaddle
import Reflex.Dom
import JS.Extras.Browser
import Web.Browser.Extension
import Web.Browser.Extension.Example

main :: IO ()
main = mainWidget $ do
  browser <- liftJSM getBrowser
  case browser of
    Nothing -> pure ()
    Just b -> runMyExtension b popup
