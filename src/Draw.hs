{-# LANGUAGE DeriveAnyClass             #-}
{-# LANGUAGE DerivingVia                #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings          #-}

module Draw
  ( Drawable, Tagged, text, color
  , toFrames
  , RGB, rgb, white, black, green, red, blue, cyan, yellow
  , mkUnmanagedWindow
  , draw
  ) where

import           Control.Applicative  (ZipList (..))
import           Data.Bifunctor       (first)
import           Data.Bits            ((.|.))
import           Data.List            (intercalate)
import           Data.Functor.Compose
import           Data.Maybe           (fromMaybe)
import           Data.Monoid
import           Data.String
import           Numeric              (showHex)

import           Graphics.X11.Xlib    hiding (Drawable, drawString)

import           Intervals

type Drawable = Tagged (First RGB) String

newtype Tagged t a = Tagged [(t, a)]
  deriving newtype (Semigroup, Monoid, Show)
  deriving (Functor, Applicative) via Compose ZipList ((,) t)

instance (Monoid t, IsString a) => IsString (Tagged t a) where
  fromString []  = mempty
  fromString str = Tagged $ (pure . pure) (fromString str)

text :: (Monoid t, IsString a) => String -> Tagged t a
text []  = mempty
text str = Tagged $ (pure . pure) (fromString str)

color :: RGB -> Tagged (First RGB) a -> Tagged (First RGB) a
color c t = bipure (pure c) () *> t
  where
    bipure a b = Tagged $ getZipList $ pure (a, b)

toFrames :: Interval -> Int -> Drawable
toFrames Work  frame = color red   "Work -> "  <> showHours frame
toFrames Break frame = color green "Break -> " <> showHours frame

showHours :: (Integral a, Show a) => a -> Drawable
showHours s =
  let (m, sec) = divMod s 60
      (hour, minu) = divMod m 60
      twoDigits n | 10 > n = '0':show n
                  | otherwise = show n
   in color white $ text $ intercalate ":" $ fmap twoDigits [hour, minu, sec]

mkUnmanagedWindow
  :: Display
  -> Screen
  -> Window
  -> Position -> Position
  -> Dimension -> Dimension
  -> IO Window
mkUnmanagedWindow dpy scr win x y w h =
  allocaSetWindowAttributes $ \attr -> do
    set_override_redirect attr True
    initColor dpy (rgb 0 0 0) >>= set_background_pixel attr
    createWindow
      dpy win
      x y w h 0
      (defaultDepthOfScreen scr)
      inputOutput
      (defaultVisualOfScreen scr)
      (cWOverrideRedirect .|. cWBackPixel .|. exposureMask) -- attrmask
      attr

data RGB = RGB Int Int Int
  deriving Show

rgb :: Int -> Int -> Int -> RGB
rgb r g b = RGB (clamp 0 255 r) (clamp 0 255 g) (clamp 0 255 b)
  where
    clamp mn mx n
      | n < mn    = mn
      | n > mx    = mx
      | otherwise = n

white, black, green, red, blue, cyan, yellow :: RGB
white = rgb 255 255 255
black = rgb 0 0 0
green = rgb 0 255 0
red   = rgb 255 0 0
blue  = rgb 0 0 255
yellow = rgb 255 255 0
cyan = rgb 0 255 255

rgbToHex :: RGB -> String
rgbToHex (RGB r g b) =
  let componentToHex n = let hex = showHex n "" in if length hex == 1 then "0" <> hex else hex
   in mconcat ["#", componentToHex r, componentToHex g, componentToHex b]

initColor :: Display -> RGB -> IO Pixel
initColor dpy c = do
  let colormap = defaultColormap dpy (defaultScreen dpy)
  (approx, _) <- allocNamedColor dpy colormap (rgbToHex c)
  pure (color_pixel approx)

draw :: Display -> Window -> Tagged (First RGB) String -> IO ()
draw dpy win (Tagged xs') = let xs = first (fromMaybe (rgb 255 255 255) . getFirst) <$> xs' in do
  fontStruc <- loadQueryFont dpy "-misc-fixed-*-*-*-*-10-*-*-*-*-*-*-*"
  let width  = widthOfScreen $ screenOfDisplay dpy $ defaultScreen dpy
      str    = concatMap snd xs
      strLen = textWidth fontStruc str
      (_, asc, _, _) = textExtents fontStruc str
      valign = (12 + fromIntegral asc) `div` 2
  moveResizeWindow dpy win
    (fromIntegral width `div` 2 - div (fromIntegral strLen) 2) 0 (fromIntegral strLen) 12

  bgcolor <- initColor dpy (rgb 0 0 0)
  let go _ [] = pure ()
      go shift ((c,s):css) = do
        gc <- createGC dpy win
        fgcolor <- initColor dpy c
        setForeground dpy gc fgcolor
        setBackground dpy gc bgcolor
        drawImageString dpy win gc shift valign s
        freeGC dpy gc
        go (shift + textWidth fontStruc s) css
  go 0 xs

  freeFont dpy fontStruc
  sync dpy False
