import Web.Browser.Extension.Example
import Web.Browser.Extension.Simulator
import Reflex.Dom

main :: IO ()
main = mainWidget $ runSimulation icon bg page popup
