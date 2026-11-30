module ArgsSpec where

import Args
import Data.Either (isLeft)
import Options.Applicative (ParserResult (Failure, Success))
import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck.Property

parseArgsMaybe = transform . parseArgs
 where
  transform (Success a) = Right a
  transform (Failure failure) = Left (show failure)
  transform _ = Left "completion"

spec :: Spec
spec = describe "Args parser" $ do
  it "is able to parse a valid command to solve the puzzle from file" $
    parseArgsMaybe ["solve", "-d", "1", "-f", "file"] `shouldBe` Right (CommandWithGlobalOptions Quiet (Solve (Args 1 (FromFile "file"))))

  it "is able to parse a valid command to solve the puzzle from standard input" $
    parseArgsMaybe ["solve", "-d", "1", "--with-input"] `shouldBe` Right (CommandWithGlobalOptions Quiet (Solve (Args 1 FromStdInput)))

  it "is able to parse a valid command to generate the scaffolding for a new day" $
    parseArgsMaybe ["generate", "-d", "1"] `shouldBe` Right (CommandWithGlobalOptions Quiet (Generate (GenerateArgs 1)))

  it "is able to parse a valid command to retrieve stats (without export)" $
    parseArgsMaybe ["stats", "-y", "2022"] `shouldBe` Right (CommandWithGlobalOptions Quiet (GetStats (StatsArgs 2022 ConsoleRender)))

  it "is able to parse a valid command to retrieve stats (with export)" $
    parseArgsMaybe ["stats", "-y", "2022", "--json"] `shouldBe` Right (CommandWithGlobalOptions Quiet (GetStats (StatsArgs 2022 JsonRender)))

  it "requires a year when retrieving stats" $
    parseArgsMaybe ["stats"] `shouldSatisfy` isLeft

  it "requires a year when retrieving stats as JSON" $
    parseArgsMaybe ["stats", "--json"] `shouldSatisfy` isLeft

  it "accepts the short verbose flag" $
    parseArgsMaybe ["-v", "solve", "-d", "1", "--with-input"]
      `shouldBe` Right (CommandWithGlobalOptions Verbose (Solve (Args 1 FromStdInput)))

  it "accepts the long verbose flag" $
    parseArgsMaybe ["--verbose", "solve", "-d", "1", "--with-input"]
      `shouldBe` Right (CommandWithGlobalOptions Verbose (Solve (Args 1 FromStdInput)))