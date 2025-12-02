module Main(main) where
import Data.Char (isSpace)

newtype Safe = Safe Int
  deriving (Show, Eq, Ord)

left (Safe s) = Safe . (`mod` 100) . (-) s

right (Safe s) = Safe . (`mod` 100) . (+) s

parse :: String -> Safe -> Safe
parse ('L' : val) = flip left (read val)
parse ('R' : val) = flip right (read val)
parse _ = error "Unexpected input"

run = result . collect . map parse . filter (not . all isSpace) . lines
  where collect = foldr (\s (h:ts) -> s h:h:ts) [Safe 50] . reverse
        result = length . filter (\ (Safe s) -> s == 0)

main :: IO ()
main = interact (show . run)
