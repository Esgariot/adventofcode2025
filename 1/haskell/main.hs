module Main (main) where

import Data.Bifunctor (Bifunctor (first), bimap)
import Data.Char (isSpace)
import Data.Function (on)
import Data.Ix (inRange)

newtype Safe = Safe Int
  deriving (Show, Eq, Ord)

newtype Triggers = Triggers Int
  deriving (Show, Eq, Ord)

instance Semigroup Triggers where
  (<>) (Triggers a) (Triggers b) = Triggers $ a + b

newtype Rotation = Rotation Int
  deriving (Show, Eq, Ord)

rotate :: Safe -> Rotation -> (Triggers, Safe)
rotate (Safe s) (Rotation v) =
  let (revs, vNorm) = v `quotRem` 100
      s' = s + vNorm
      revolved = if s /= 0 && not (inRange (1, 99) s') then 1 else 0
   in bimap Triggers Safe (abs revs + revolved, s' `mod` 100)

parse :: String -> Rotation
parse (d : val) = Rotation $ p d $ read val
  where
    p 'L' = (* (-1))
    p 'R' = id
    p _ = error "Unexpected input"

run = collect . map parse . reverse . filter (not . all isSpace) . lines
  where
    collect = foldr step (Triggers 0, Safe 50)
    step rot (t, s) = first (t <>) $ rotate s rot

main :: IO ()
main = interact (show . run)
