import Test.Hspec (hspec)
import qualified Wd01
import qualified Wd02a
import qualified Wd02b
import qualified Wd02c
import qualified Wd02d
import qualified Wd03
import qualified Wd04
import qualified Wd05
import qualified Wd06

main :: IO ()
main = hspec $ do
  Wd01.tests
  Wd02a.tests
  Wd02b.tests
  Wd02c.tests
  Wd02d.tests
  Wd03.tests
  Wd04.tests
  Wd05.tests
  Wd06.tests
