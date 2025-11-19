{-# LANGUAGE OverloadedStrings #-}

module Main where

import           Control.Concurrent (threadDelay)

import           Data.Time          (getCurrentTime)
import           Graphics.X11       hiding (Drawable)

import           Data.Sequence      (Sequence, consume)
import           Draw
import           Intervals
import           Stats

drawEvery :: Display -> Window -> Int -> [Drawable] -> IO ()
drawEvery _   _   _    []     = pure ()
drawEvery dpy win rate (d:ds) = do
  draw dpy win d
  threadDelay (rate * 1000000)
  drawEvery dpy win rate ds

resume :: Display -> Window -> IO ()
resume dpy win = do
  draw dpy win (color white "resume")
  allocaXEvent $ \e -> do
    sync dpy True
    nextEvent' dpy e
  where
    nextEvent' d e = do
      isButtonPress <- checkTypedEvent dpy buttonPress e
      if | isButtonPress -> pure ()
         | otherwise     -> threadDelay 33333 >> nextEvent' d e

loop :: Display -> Window -> Sequence (Interval, [Int]) -> IO ()
loop dpy win = consume $ \(i, ns) rec -> do
  start <- getCurrentTime
  drawEvery dpy win 1 $ fmap (toFrames i) ns
  end   <- getCurrentTime
  toByteString ".intervals-log" (Trace {start, end, value = i})
  resume dpy win
  rec

defaultIntervals :: Sequence (Interval, [Int])
defaultIntervals = intervals 5 (minutes 25) (minutes 5) (minutes 30)

main :: IO ()
main = do
  dpy <- openDisplay ""
  let dflt = defaultScreen dpy
      scr = defaultScreenOfDisplay dpy
  rootw <- rootWindow dpy dflt
  win   <- mkUnmanagedWindow dpy scr rootw 0 0 1 1
  setTextProperty dpy win "intervals" wM_NAME
  setTextProperty dpy win "intervals" wM_CLASS
  mapWindow dpy win
  selectInput dpy win buttonPressMask

  loop dpy win defaultIntervals

  closeDisplay dpy
