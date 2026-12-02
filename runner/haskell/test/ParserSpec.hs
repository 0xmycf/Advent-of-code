-- | Shared parser helpers use Megaparsec while preserving their value semantics.
module ParserSpec (tests) where

import Control.Exception (ErrorCall (..), evaluate, try)
import Data.Char (isAlpha)
import Data.Foldable (toList)
import Data.List (isInfixOf)
import Data.Text qualified as T
import Data.Void (Void)
import Lib (FromChar (..), FromString (..))
import Lib qualified
import Linear.V2 (V2 (V2))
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
    , testCase "FromChar derives its unsafe variant from the checked one" $ do
        fromChar 'x' @?= Right (Letter 'x')
        fromCharUnsafe 'x' @?= Letter 'x'
        result <- try (evaluate (fromCharUnsafe '1' :: Letter))
        assertError "Got digit" result
    , testCase "FromString derives its unsafe variant from the checked one" $ do
        fromString "ab" @?= Right (Word2 "ab")
        fromStringUnsafe "ab" @?= Word2 "ab"
        result <- try (evaluate (fromStringUnsafe "abc" :: Word2))
        assertError "Got length" result
    , testCase "pointsWhere selects grid points by position and character" $ do
        let grid = ["#.#", "", ".#"]
        toList (Lib.pointsWhere (\_ c -> c == '#') grid) @?= [V2 0 0, V2 0 2, V2 2 1]
        toList (Lib.pointsWhere (\(V2 row _) c -> row > 0 && c == '.') grid) @?= [V2 2 0]
        toList (Lib.pointsWhere (\_ _ -> True) []) @?= []
    , testCase "comma-list files return values or parse failures" $
        withSystemTempDirectory "aoc-megaparsec" $ \root -> do
            let path = root </> "sample.txt"
            writeFile path "1,20,300"
            Lib.commaListParser path >>= (@?= Right [1,20,300])
            writeFile path "1,,3"
            result <- Lib.commaListParser path
            assertBool "malformed list" (case result of Left _ -> True; Right _ -> False)
    ]

-- | Minimal 'FromChar' instance accepting letters.
newtype Letter = Letter Char
    deriving (Eq, Show)

instance FromChar Letter where
    fromChar c = if isAlpha c then Right (Letter c) else Left "digit"

-- | Minimal 'FromString' instance accepting two characters.
newtype Word2 = Word2 String
    deriving (Eq, Show)

instance FromString Word2 where
    fromString s = if length s == 2 then Right (Word2 s) else Left "length"

-- | Require an 'error' call carrying the expected message.
assertError :: String -> Either ErrorCall a -> Assertion
assertError expected = \case
    Left (ErrorCall message) -> message @?= expected
    Right _ -> assertFailure "Expected an error call"
