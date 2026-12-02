-- | Shared parser helpers use Megaparsec while preserving their value semantics.
module ParserSpec (tests) where

import Data.List (isInfixOf)
import Data.Text qualified as T
import Data.Void (Void)
import Lib qualified
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit
import Text.Megaparsec qualified as MP
import Text.Megaparsec.Char qualified as MC

-- | Check composition, input streams, signed/prefix integers and file-based lists.
tests :: TestTree
tests = testGroup "Megaparsec helpers"
    [ testCase "shared parse composes Megaparsec combinators" $
        Lib.parse (MC.char 'a' *> MC.string "bc" :: Lib.Parser' String) "abc" @?= Right "bc"
    , testCase "generic parse supports Text streams" $
        Lib.parse (MC.string (T.pack "ok") :: MP.Parsec Void T.Text T.Text) (T.pack "ok") @?= Right (T.pack "ok")
    , testCase "integers retain optional minus and prefix parsing" $ do
        Lib.parse (Lib.int :: Lib.Parser' Int) "123" @?= Right 123
        Lib.parse (Lib.int :: Lib.Parser' Int) "-123" @?= Right (-123)
        Lib.parse (Lib.int :: Lib.Parser' Int) "12tail" @?= Right 12
    , testCase "invalid input provides a located Megaparsec error" $
        case Lib.parse (Lib.int :: Lib.Parser' Int) "--1" of
            Left problem -> assertBool "source position" ("(source):1:2" `isInfixOf` MP.errorBundlePretty problem)
            Right _ -> assertFailure "Malformed sign was accepted"
    , testCase "comma-list files return values or parse failures" $
        withSystemTempDirectory "aoc-megaparsec" $ \root -> do
            let path = root </> "sample.txt"
            writeFile path "1,20,300"
            Lib.commaListParser path >>= (@?= Right [1,20,300])
            writeFile path "1,,3"
            result <- Lib.commaListParser path
            assertBool "malformed list" (case result of Left _ -> True; Right _ -> False)
    ]
