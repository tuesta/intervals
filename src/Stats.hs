{-# LANGUAGE DeriveAnyClass    #-}
{-# LANGUAGE OverloadedStrings #-}

module Stats where

import           GHC.Generics

import           Data.Binary
import           Data.Binary.Get
import qualified Data.ByteString.Internal      as BS
import qualified Data.ByteString.Lazy          as BL
import qualified Data.ByteString.Lazy.Internal as BL
import           Data.Time

data Trace a = Trace
  { start :: UTCTime
  , end   :: UTCTime
  , value :: a
  } deriving (Generic, Binary)

instance Show a => Show (Trace a) where
  show Trace{start, end, value} = unwords ["|>", show start, "-->", show value, "<--", show end, "<|"]

toByteString :: Binary a => FilePath -> Trace a -> IO ()
toByteString filename = BL.appendFile filename . encode

instance Binary UTCTime where
  put (UTCTime (ModifiedJulianDay d) t) = do
    put d
    put (toRational t)
  get = do
    d <- get
    t <- get
    pure $ UTCTime (ModifiedJulianDay d) ({-# SCC diffTimeFromRational #-} fromRational t)

fromByteString :: (Binary a, Show a) => BL.ByteString -> [a]
fromByteString bytes0 = go decoder bytes0
  where
    decoder = runGetIncremental get
    go (Partial k) input = go (k . takeHeadChunk $ input) (dropHeadChunk input)
    go (Done leftover _consumed trade) input = trade : go decoder (BL.chunk leftover input)
    go (Fail leftover _consumed msg) input
      | BL.null (BL.chunk leftover input) = []
      | otherwise = error msg

takeHeadChunk :: BL.ByteString -> Maybe BS.ByteString
takeHeadChunk lbs =
  case lbs of
    (BL.Chunk bs _) -> Just bs
    _               -> Nothing

dropHeadChunk :: BL.ByteString -> BL.ByteString
dropHeadChunk lbs =
  case lbs of
    (BL.Chunk _ lbs') -> lbs'
    _                 -> BL.Empty
