module Part7.Tests where

import Test.Tasty.HUnit

import Part7.Parser

pureSix :: Parser Int
pureSix = pure 6
pureSeven :: Parser Int
pureSeven = pure 7

plusSix = (+6)
mulSeven = (*7)

unit_fmap_pure = do
    runParser pureSix "abc" @?= Right ("abc", 6)

unit_fmap_id = do
    runParser (fmap id pureSix) "abc" @?= Right ("abc", 6)

unit_fmap_compose = do
    runParser (fmap (plusSix . mulSeven) pureSix) "abc" @?= Right ("abc", 48)
    runParser (fmap (plusSix . mulSeven) pureSix) "abc" @?= 
        runParser ((fmap plusSix . fmap mulSeven) pureSix) "abc"

unit_applicative = do
    runParser ((*) <$> pureSix <*> pureSeven) "abc" @?= Right ("abc", 42)
    runParser ((^) <$> pureSeven <*> pureSix) "abc" @?= Right ("abc", 117649)
    runParser ((+) <$> Parser  (\"123" -> Right ("3", 12)) <*> Parser (\"3" -> Right ("", 3))) "123" @?= Right ("", 15)

unit_monad = do
    runParser (do 
        six <- return 6
        ch1 <- takeChar
        ch2 <- takeChar
        return $ (show six) ++ [ch1, ch2]
        ) "123" @?= Right ("3", "612") where
            takeChar = Parser $ \(x:t) -> Right (t, x)

unit_fail = do
    runParser (fail "unit_fail" :: Parser ()) "123" @?= Left "unit_fail"

unit_eofP = do
    runParser eofP "123" @?= Left "expected EOF, but got `123`"
    runParser eofP "" @?= Right ("", ())

unit_charP = do 
    runParser (charP '1') "" @?= Left "expected 1, but got ``"
    runParser (charP '1') "123" @?= Right ("23", ())

prop_charP :: String -> Char -> Bool
prop_charP s ch = runParser (charP ch) s == (case s of 
        "" -> Left $ "expected " ++ [ch] ++ ", but got ``"
        (x:tail) | x /= ch -> Left $ "expected " ++ [ch] ++ ", but got `" ++ s ++ "`"
        (x:tail) | x == ch -> Right (tail, ())
    )

unit_stringP = do
    runParser (stringP "12") "123" @?= Right ("3", ())
    runParser (stringP "12") "131" @?= Left "Expected `12`, but got `131`"

unit_sepBy = do
    runParser (sepBy (stringP "12") (stringP "3")) "" @?= Right ("", [])
    runParser (sepBy (stringP "12") (stringP "")) "1212" @?= Right ("", [(), ()])
    runParser (sepBy (anyCharP) (stringP ",")) "1,3,4,5678" @?= Right ("678", "1345")

unit_sepBy1 = do
    runParser (sepBy1 (stringP "12") (stringP "")) "1212" @?= Right ("", [(), ()])
    runParser (sepBy1 (stringP "12") (stringP "")) "312" @?= Left ("Expected `12`, but got `312`")
