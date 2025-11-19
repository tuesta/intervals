module Main where

import           Data.List            (groupBy)
import           System.Environment   (getArgs)

import qualified Data.ByteString.Lazy as BL
import           Data.Time

import           Intervals
import           Stats

printBar :: String -> Int -> String
printBar info n = unwords [info, "|", showTwo n <> ":", replicate n '■']
  where
    showTwo d | 2 > length (show d) = '0':show d
              | otherwise = show d

intervalsForDay :: [Trace Interval] -> [(Day, Int)]
intervalsForDay ts = zip days $ fmap (length . filter isWork . fmap value) $ groupByDay
  where
    days = fmap (getDay . head) groupByDay
    groupByDay = groupBy (\t1 t2 -> getDay t1 == getDay t2) ts
    getDay Trace{ end = (UTCTime day _) } = day
    isWork Work = True
    isWork _    = False

average :: [(Day, Int)] -> Double
average ds = fromIntegral (sum (fmap snd ds)) / fromIntegral (length ds)

compressGraph :: [(Day, Int)] -> IO ()
compressGraph
  = mapM_ (putStrLn. uncurry printBar')
  . uncurry zipPreserve
  . fmap compress
  . unzip
  where
    printBar' mD mI = printBar (maybe "EXTRA" show mD) (maybe 0 id mI)
    compress ns = case sum ns `divMod` 12 of
      (completeDays, rest) -> replicate completeDays 12 ++ [rest]

zipPreserve :: [a] -> [b] -> [(Maybe a, Maybe b)]
zipPreserve []     []     = []
zipPreserve []     (b:bs) = (Nothing, Just b) : zipPreserve [] bs
zipPreserve (a:as) []     = (Just a, Nothing) : zipPreserve as []
zipPreserve (a:as) (b:bs) = (Just a, Just b)  : zipPreserve as bs

-- TODO necesito arreglar la hora UTC to TimeZone
main :: IO ()
main = do
  args <- getArgs
  file <- BL.readFile "/home/tuesta/.intervals-log"
  let graph = intervalsForDay $ fromByteString @(Trace Interval) file
  case args of
    ["-c"] -> compressGraph graph
    _      -> mapM_ (\(day, n) -> putStrLn $ printBar (show day) n) $ graph
  print $ last $ fromByteString @(Trace Interval) file
  print (length graph)
  print $ (length graph * 12) - (sum $ fmap snd $ graph)
  print $ average graph
