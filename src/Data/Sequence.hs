module Data.Sequence
  ( Sequence (..)
  , head, tail, uncons

  , repeat, cycle, iterate, unfoldr

  , filter
  , (!!)
  , concat
  , intercalate, intersperse
  , drop, dropWhile
  , splitAt, span, break
  , group, groupBy
  , zip, zipWith, unzip

  , take, takeWhile

  , consume
  ) where

import qualified Data.List          as L
import           Data.List.NonEmpty (NonEmpty (..))
import           Numeric.Natural
import           Prelude            hiding (break, concat, cycle, drop,
                                     dropWhile, filter, head, iterate, repeat,
                                     span, splitAt, tail, take, takeWhile,
                                     unzip, zip, zipWith, (!!))
import qualified Prelude            as P

data Sequence a = a :< Sequence a
  deriving (Functor, Foldable, Traversable)
infixr 5 :<


fromList :: [a] -> Sequence a
fromList = foldr (:<) (error "finite list")

toList :: Sequence a -> [a]
toList = foldr (:) []

head :: Sequence a -> a
head (a :< _) = a

tail :: Sequence a -> Sequence a
tail (_ :< as) = as

uncons :: Sequence a -> (a, Sequence a)
uncons (a :< as) = (a, as)


repeat :: a -> Sequence a
repeat a = a :< repeat a

cycle :: NonEmpty a -> Sequence a
cycle as = foldr (:<) (cycle as) as

iterate :: (a -> a) -> a -> Sequence a
iterate f a = fromList (L.iterate' f a)

unfoldr :: (b -> (a, b)) -> b -> Sequence a
unfoldr step = fromList . L.unfoldr (Just . step)


filter :: (a -> Bool) -> Sequence a -> Sequence a
filter p = fromList . P.filter p . toList

(!!) :: Sequence a -> Natural -> a
(a :< _)  !! 0 = a
(_ :< as) !! n = as !! pred n
infixl 9  !!

concat :: Sequence [a] -> Sequence a
concat (as :< ass) = foldr (:<) (concat ass) as


intercalate :: [a] -> Sequence [a] -> Sequence a
intercalate as ass = concat (intersperse as ass)

intersperse :: a -> Sequence a -> Sequence a
intersperse sep (a :< as) = a :< sep :< intersperse sep as


drop :: Natural -> Sequence a -> Sequence a
drop n = fromList . P.drop (fromIntegral n) . toList

dropWhile :: (a -> Bool) -> Sequence a -> Sequence a
dropWhile p = fromList . P.dropWhile p . toList


splitAt :: Natural -> Sequence a -> ([a], Sequence a)
splitAt n = fmap fromList . P.splitAt (fromIntegral n) . toList

span :: (a -> Bool) -> Sequence a -> ([a], Sequence a)
span p = fmap fromList . P.span p . toList

break :: (a -> Bool) -> Sequence a -> ([a], Sequence a)
break p = span (not . p)


group :: Eq a => Sequence a -> Sequence [a]
group = groupBy (==)

groupBy :: (a -> a -> Bool) -> Sequence a -> Sequence [a]
groupBy p = fromList . L.groupBy p . toList


zip :: Sequence a -> Sequence b -> Sequence (a, b)
zip = zipWith (,)

zipWith :: (a -> b -> c) -> Sequence a -> Sequence b -> Sequence c
zipWith f as bs = fromList $ P.zipWith f (toList as) (toList bs)

unzip :: Sequence (a, b) -> (Sequence a, Sequence b)
unzip = (\(as, bs) -> (fromList as, fromList bs)) . P.unzip . toList


take :: Natural -> Sequence a -> [a]
take n = P.take (fromIntegral n) . toList

takeWhile :: (a -> Bool) -> Sequence a -> [a]
takeWhile p = P.takeWhile p . toList

consume :: (a -> b -> b) -> Sequence a -> b
consume f = foldr f (error "the end of infinity")
