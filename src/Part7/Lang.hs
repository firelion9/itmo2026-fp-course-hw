module Part7.Lang  where
import Util (notImplementedYet)
import Part7.Parser
import Control.Applicative
import Data.Char

-- https://developer.valvesoftware.com/wiki/KeyValues


data Lang =
    File [Lang]
    | Macro String [String]
    | KeyOrValue String
    | KeyValuePair String Lang
    | CondKeyValuePair String Lang Cond
    | List [Lang]
    deriving (Show, Eq)

data Cond = Positive String | Negative String 
    deriving (Show, Eq)

parse :: String -> Either String Lang
parse s = fmap snd $ runParser file s

file :: Parser Lang
file = fmap File $ repeatP basic <* hidden <* eofP

charPredP description pred = Parser $ \ s -> case s of
    ""                -> Left $ "Expected " ++ description ++ ", but got EOF"
    (x:tail) | pred x -> Right (tail, x)
    _                 -> Left $ "Expected " ++ description ++ ", but got `" ++ s ++ "`"

repeatP p = repeatP1 p <|> pure []

repeatP1 p = do
    a <- p
    tail <- repeatP p <|> return []
    return $ a:tail

comment = charP '/' >> charP '/' 
            >> (repeatP $ charPredP "comment body" $ \x -> x /= '\n')
            <* (charP '\n' <|> eofP)

ws = charPredP "whitespace" isSpace
spaceOrTab = charPredP "space or tab" $
    \s -> s == ' ' || s == '\t'

hidden = repeatP 
    ((ws >> pure ()) <|> (comment >> pure ()))
    >> pure ()

token = repeatP1 $ charPredP "token char" $ \c -> 
    c /= '{' && c /= '}'
    && c /= '[' && c /= ']'
    && (not $ isSpace c)
    && c /= '"'

quoted = charP '"' >> repeatP quotedSymbol <* charP '"' where
    quotedSymbol :: Parser Char
    quotedSymbol = (charP '\\' >> fmap mapEscape anyCharP)
        <|> charPredP "non-special char" nonSpecialChar where
            mapEscape 'n'  = '\n'
            mapEscape 't'  = '\t'
            mapEscape '"'  = '"'
            mapEscape '\\' = '\\'
            mapEscape a    = a

            nonSpecialChar '"'  = False
            nonSpecialChar '\\' = False
            nonSpecialChar _    = True


maybeQuoted = quoted <|> token

basic :: Parser Lang
basic = macro <|> keyValuePair

keyOrValue = fmap KeyOrValue maybeQuoted

cond = do
    hidden
    charP '['
    hidden
    constructor <- (charP '!' >> hidden >> pure Negative) <|> pure Positive
    charP '$'
    sym <- token
    charP ']'
    return $ constructor sym

keyValuePair = do
    hidden
    KeyOrValue key <- keyOrValue
    hidden
    value <- list <|> keyOrValue
    (fmap (CondKeyValuePair key value) cond) <|> (pure $ KeyValuePair key value)

list = hidden >> charP '{'
    >> (fmap List $ repeatP $ hidden >> basic)
    <* hidden <* charP '}'

macro = do
    hidden
    charP '#'
    hidden
    cmd <- token
    hidden
    options <- sepBy maybeQuoted hidden
    return $ Macro cmd options
 
parseTree :: Lang -> ([(String, String)], [(String, String)])
parseTree l = go "" l ([], []) where
    go :: String -> Lang -> ([(String, String)], [(String, String)]) -> ([(String, String)], [(String, String)])
    go ctx (File ls) acc = foldr (\l acc -> go ctx l acc) acc ls
    go ctx (KeyValuePair k v) acc = go (ctx ++ "/" ++ k) v acc 
    go ctx (CondKeyValuePair k v _) acc = go (ctx ++ "/" ++ k) v acc
    go ctx (KeyOrValue v) (defs, includes) = ((ctx, v):defs, includes)
    go ctx (List ls) acc = foldr (\l acc -> go ctx l acc) acc ls
    go ctx (Macro op args) acc@(defs, includes) = case (op, args) of
        ("include", [path]) -> (defs, (ctx, path):includes)
        otherwise           -> acc
