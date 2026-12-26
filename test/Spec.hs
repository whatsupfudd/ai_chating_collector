import Test.Hspec (hspec)
import qualified Wd01

main :: IO ()
main = hspec $ do
  Wd01.tests
