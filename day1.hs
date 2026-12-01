import Data.List
import Control.Arrow

main = do
  xs <- return . map snd . sort . map (length &&& head ) . group . sort . map read . lines =<< getContents
  let ppt3 = print . product . take 3
  ppt3 $ reverse xs
  ppt3 $         xs
