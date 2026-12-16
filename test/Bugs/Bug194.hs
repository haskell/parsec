module Bugs.Bug194 ( main ) where

import Test.Tasty
import Test.Tasty.HUnit

import Text.Parsec.Error

main :: TestTree
main =
  testCase "Formatting multiple messages in showErrorMessages (#194)" $ do
    showMsgs [] @?= "unknown parse error"
    showMsgs [Expect ""] @?= ""
    showMsgs [Expect "a"] @?= "\nexpecting a"
    showMsgs [Expect "a", Expect "b"] @?= "\nexpecting a or b"
    showMsgs [Expect "a", Expect "b", Expect "c"] @?= "\nexpecting a, b or c"
    showMsgs [Expect "a", Expect "b", Expect "c", Expect "d"] @?= "\nexpecting a, b, c or d"
    showMsgs [Expect "a", Expect "", Expect "b", Expect "a", Expect "c"] @?= "\nexpecting a, b or c"
    showMsgs [Message "m1", Message "m2", Message "m3"] @?= "\nm1, m2 or m3"
    showMsgs [UnExpect "x", Expect "a", Expect "b", Expect "c"] @?= "\nunexpected x\nexpecting a, b or c"
  where
    showMsgs :: [Message] -> String
    showMsgs = showErrorMessages "or" "unknown parse error" "expecting" "unexpected" "end of input"
