import Read
import Test.Hspec
import Write

--import           Cqe

main :: IO ()
main = hspec $ do
  describe "liburing" $ do
    readTests
    writeTests

--   cqeTests
