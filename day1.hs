import Data.List

main = do
  xs <- return . map (\l->(length l, head l)) . group . sort . map read . lines =<< getContents
  let ((_,a):(_,b):(_,c):_) = sortBy (flip compare) xs in print $ a*b*c
  let ((_,a):(_,b):(_,c):_) = sortBy       compare  xs in print $ a*b*c
