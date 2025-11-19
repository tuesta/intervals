module Configuration where

import           Data.Functor.Identity
import           Prelude               hiding (break)

import           Text.Parsec
import           Text.Parsec.Perm

data Config = Config
  { work         :: Int  -- ^ in seconds
  , break        :: Int  -- ^ in seconds
  , longBreak    :: Int  -- ^ in seconds
  , pauseBetween :: Bool
  } deriving Show

defaultConfig :: Config
defaultConfig = Config
  { work = 25
  , break = 5
  , longBreak = 30
  , pauseBetween = True
  }

field
  :: Stream s m Char
  => (Config -> a)
  -> String
  -> ParsecT s u m b
  -> (a, ParsecT s u m b)
field e name val = (,) (e defaultConfig) $
  wrapSkip (try $ string name) *> wrapSkip (try $ char '=') *> val

value :: forall a s u m. (Stream s m Char, Read a) => ParsecT s u m a
value = fmap read (wrapSkip end)

end :: Stream s m Char => ParsecT s u m String
end = many (noneOf ",}\n\r")

perms :: Parsec String st Config
perms = permute $ Config
  <$?> field work "work" timeFunction
  <|?> field break "break" timeFunction
  <|?> field longBreak "longBreak" timeFunction
  <|?> field pauseBetween "withPause" value

function :: forall a b s u m. (Stream s m Char, Read a) => (a -> b) -> String -> ParsecT s u m b
function f name = do
  val <- wrapSkip (try $ string name) *> value @a
  pure $ f val

minutes :: Int -> Int
minutes n | n < 0 = undefined
          | otherwise = n * 60

hours :: Int -> Int
hours n | n < 0 = undefined
        | otherwise = n * 3600

timeFunction :: ParsecT String u Identity Int
timeFunction = function minutes "minutes" <|> function hours "hours" <|> value

parseConfig :: ParsecT String u Identity Config
parseConfig = do
  r <- wrapSkip (try (char '{')) *> perms
  pure r

--x = runParser parseConfig [] "Config" str

str :: String
str = "{ work = minutes 25 }"

wrapSkip :: Stream s m Char => ParsecT s u m b -> ParsecT s u m b
wrapSkip p = spaces *> p >>= (\r -> spaces *> pure r)
