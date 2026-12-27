module Part7.Tests where

import Control.Applicative (empty, (<|>))
import Data.Either (isLeft)
import Test.Tasty.HUnit
import Part7.Parser
import Part7.Lang

same :: Eq a => Parser a -> Parser a -> String -> Bool
same p q s = runParser p s == runParser q s

prop_functor :: String -> Bool
prop_functor s =
  same (fmap id p) p s &&
  same (fmap (not . (== '+')) p) (fmap not (fmap (== '+') p)) s
  where p = anyCharP

prop_applicative :: String -> Bool
prop_applicative s =
  same (pure id <*> p) p s &&
  same (pure (.) <*> u <*> v <*> p) (u <*> (v <*> p)) s &&
  same (pure (== '+') <*> pure '-') (pure False) s &&
  same (v <*> pure '+') (pure ($ '+') <*> v) s
  where
    p = anyCharP
    u = p *> pure not
    v = fmap (==) p

prop_alternative :: String -> Bool
prop_alternative s =
  same (empty <|> p) p s &&
  same (p <|> empty) p s &&
  same ((p <|> q) <|> r) (p <|> (q <|> r)) s
  where
    p = stringP "ab"
    q = charP 'a'
    r = charP 'b'

prop_monad :: String -> Bool
prop_monad s =
  same (pure 'a' >>= charP) (charP 'a') s &&
  same (anyCharP >>= pure) anyCharP s &&
  same ((anyCharP >>= charP) >>= next) (anyCharP >>= \x -> charP x >>= next) s
  where next () = anyCharP

prop_monadFail :: String -> Bool
prop_monadFail s = same (fail "stop" >>= charP) (fail "stop") s

unit_instances :: Assertion
unit_instances = do
  runParser (fmap (== 'a') anyCharP) "ab" @?= Right ("b", True)
  runParser (pure 5 :: Parser Int) "ab" @?= Right ("ab", 5)
  runParser ((,) <$> anyCharP <*> anyCharP) "abc" @?= Right ("c", ('a','b'))
  runParser (stringP "ab" <|> charP 'a') "ac" @?= Right ("c", ())
  runParser (charP 'a' <|> stringP "ab") "abc" @?= Right ("bc", ())
  runParser (anyCharP >>= charP) "aab" @?= Right ("b", ())
  runParser (fail "stop" :: Parser Char) "a" @?= Left "stop"

unit_basic :: Assertion
unit_basic = do
  runParser eofP "" @?= Right ("", ())
  assertBool "eofP" (isLeft (runParser eofP "x"))
  runParser anyCharP "abc" @?= Right ("bc", 'a')
  assertBool "anyCharP" (isLeft (runParser anyCharP ""))
  runParser (charP 'a') "abc" @?= Right ("bc", ())
  assertBool "charP" (isLeft (runParser (charP 'a') "b"))
  runParser (stringP "") "abc" @?= Right ("abc", ())
  runParser (stringP "ab") "abc" @?= Right ("c", ())
  assertBool "stringP" (isLeft (runParser (stringP "ab") "a"))

unit_lists :: Assertion
unit_lists = do
  let p = charP 'a' *> pure 'a'
      comma = charP ','
  runParser (sepBy p comma) "x" @?= Right ("x", [])
  runParser (sepBy p comma) "a,a!" @?= Right ("!", "aa")
  runParser (sepBy1 p comma) "a," @?= Right (",", "a")
  assertBool "sepBy1" (isLeft (runParser (sepBy1 p comma) ""))
  runParser (optional '?' p) "abc" @?= Right ("bc", 'a')
  runParser (optional '?' p) "xyz" @?= Right ("xyz", '?')

unit_brainfuck :: Assertion
unit_brainfuck = do
  parse "" @?= Right (Program [])
  parse "><+-.," @?= Right (Program [MoveRight, MoveLeft, Inc, Dec, Output, Input])
  parse "add + 1" @?= Right (Program [Inc])
  parse "[]" @?= Right (Program [Loop []])
  parse "++[>+<-]." @?= Right (Program [Inc, Inc, Loop [MoveRight, Inc, MoveLeft, Dec], Output])
  parse "[+[.-]]" @?= Right (Program [Loop [Inc, Loop [Output, Dec]]])
  assertBool "missing ]" (isLeft (parse "+[[]"))
  assertBool "extra ]" (isLeft (parse "[]]+"))
