module Config where

import           Numeric (showHex)

-- TODO podria cambiar la api pero seria recrear xmobar

data RGB = RGB Int Int Int

rgb :: Int -> Int -> Int -> RGB
rgb r g b = RGB (clamp 0 255 r) (clamp 0 255 g) (clamp 0 255 b)
  where
    clamp mn mx n
      | n < mn    = mn
      | n > mx    = mx
      | otherwise = n

green, orange, red :: RGB
green = rgb 56 224 56
orange = rgb 239 89 57
red = rgb 249 38 114

rgbToHex :: RGB -> String
rgbToHex (RGB r g b) =
  let componentToHex n = let hex = showHex n "" in if length hex == 1 then "0" <> hex else hex
   in mconcat ["#", componentToHex r, componentToHex g, componentToHex b]

data States = States
  { low    :: (Int, RGB)
  , high   :: (Int, RGB)
  , normal :: RGB
  }

data Template
  = Fc RGB Template
  | Text String
  | Combine Template Template

text :: String -> Template
text = Text

fc :: RGB -> Template -> Template
fc c1 (Fc _ t) = fc c1 t
fc c1 t        = Fc c1 t

combine :: Template -> Template -> Template
combine (Text txt1) (Text txt2) = Text (txt1 <> txt2)
combine t1 t2                   = Combine t1 t2

toString :: Template -> String
toString (Fc c t)        = mconcat ["<fc=", rgbToHex c, ">", toString t,"</fc>"]
toString (Text txt)      = txt
toString (Combine t1 t2) = toString t1 <> toString t2

data Plugin = Plugin
  { template :: Template
  , states   :: States
  , rate     :: Int
  }

data Battery = Battery
  { current  :: Template
  , charging :: Template
  , charged  :: Template
  , batteryP :: Plugin
  }

toXPlug :: Plugin -> ([String], Int)
toXPlug Plugin
  { template, rate, states = States {low = (nl, cl), high = (nh, ch), normal = cn}
  } =
  ( [ "-t", toString template
    , "-L", show nl, "-H", show nh
    , "-l", rgbToHex cl, "-n", rgbToHex cn, "-h", rgbToHex ch
    ]
  , div rate 10
  )
