import Data.List

bestBy cmp = map snd . sortBy cmp . map (\l->(length l, head l))

main = do
  xs <- return . group . sort . map read . lines =<< getContents
  let (a:b:c:_) = bestBy (flip compare) xs in print $ a*b*c
  let (a:b:c:_) = bestBy       compare  xs in print $ a*b*c
