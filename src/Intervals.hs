{-# LANGUAGE DeriveAnyClass    #-}
{-# LANGUAGE OverloadedStrings #-}

module Intervals where

import           Data.List     (intersperse)
import           GHC.Generics

import           Data.Binary

import           Data.Sequence (Sequence)
import qualified Data.Sequence as S

minutes :: Int -> Int
minutes n | n < 0 = error "negative numbers are invalid"
          | otherwise = n * 60

hours :: Int -> Int
hours n | n < 0 = error "negative numbers are invalid"
        | otherwise = minutes n * 60

data Interval = Work | Break
  deriving (Generic, Show)
  deriving anyclass Binary

states :: Int -> [Int]
states n | n > 0 = n : states (pred n)
         | otherwise = []

intervals :: Int -> Int -> Int -> Int -> Sequence (Interval, [Int])
intervals rounds w bs bl
  = (fmap . fmap) states
  $ S.intercalate [(Break, bl)]
  $ S.repeat
  $ intersperse (Break, bs)
  $ replicate rounds (Work, w)
