import Numeric
import Data.Char
import Data.List

parse s = case tail (init s) of
  "oct"     -> (read . ($ "") . showOct)
  "bksp"    -> (`div` 10)
  ['*',d]   -> (* digitToInt d)
  ['/',d]   -> (`div` digitToInt d)
  [d]       -> ((+ digitToInt d) . (* 10))
  [d,_,_,e] -> read . map (\c -> if c==d then e else c) . show

main = do
  funs <- return .  map parse . words =<< getContents
  let press = nub . takeWhile (< 10000) . sort . (>>= \x -> map ($ x) funs)
  print . sum . press . press . press $ [0]
  let prez xs = let xs' = press xs in if xs==xs' then xs else prez xs'
  print . sum . prez $ [0]
