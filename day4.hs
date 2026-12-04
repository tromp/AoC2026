import Data.List
import Data.List.Split
import Data.Maybe

cost s = fromJust $ find hasRepr [1..] where
  hasRepr n = all singular . transpose $ chunksOf n s
  singular = (<= 1) . length . filter (/=  '?') . nub . sort

main = do
  bc <- getContents
  print . sum . map cost . lines $ bc
  print . cost . filter (/= '\n') $ bc
