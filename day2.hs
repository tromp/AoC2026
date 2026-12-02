import Data.List
import Data.Maybe

foo c = fromJust . lookup c $ zip "oygbvr" [1..]

step i j = if j<=i then 6+j-i else j-i

main = do
  ways <- return . map foo =<< getContents
  print . sum $ zipWith step (0:ways) ways
  let rways = reverse . sort $ ways
  print . sum $ zipWith step (0:rways) rways
