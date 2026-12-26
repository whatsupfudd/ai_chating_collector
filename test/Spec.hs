import Test.Hspec (hspec)
import qualified Wd01
import qualified Wd02a
import qualified Wd02b

main :: IO ()
main = hspec $ do
  Wd01.tests
  Wd02a.tests
  Wd02b.tests
