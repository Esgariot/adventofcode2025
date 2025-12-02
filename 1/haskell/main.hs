module Main (main) where

import Data.Bifunctor (Bifunctor (first), bimap)
import Data.Char (isSpace)
import Data.Function (on)

newtype Safe = Safe Int
  deriving (Show, Eq, Ord)

newtype Triggers = Triggers Int
  deriving (Show, Eq, Ord)

instance Semigroup Triggers where
  (<>) (Triggers a) (Triggers b) = Triggers $ a + b

data Rotation = L Int | R Int

rotate :: Safe -> Rotation -> (Triggers, Safe)
rotate (Safe s) = bimap Triggers Safe . (`trigger` 100) . rot
  where
    rot (L v) = s - v
    rot (R v) = s + v
    trigger a b = case a `divMod` b of
      (0, 0) -> (1, 0)
      x | s /= 0 -> first abs x
      _ -> (abs $ a `quot` b, a `mod` b)
-- alternatively: v `div` 100  + if s - v <= 0 or s + v >= 100 

parse :: String -> Rotation
parse (d : val) = p d $ read val
  where
    p 'L' = L
    p 'R' = R
    p _ = error "Unexpected input"

run = collect . map parse . reverse . filter (not . all isSpace) . lines
  where
    collect = foldr step (Triggers 0, Safe 50)
    step rot (t, s) = first (t <>) $ rotate s rot

main :: IO ()
main = interact (show . run)
