import Data.List
import Data.Maybe
import Control.Monad
import Data.List.Split
import qualified Data.Map.Strict as M

readNode :: String -> [(Int, [Int])]
readNode s = (node, nbs): map (, [node]) nbs where (node:nbs) = map read $ splitOneOf "-," s

diamond (x,y) 0 = [(x,y)]
diamond (x,y) n = do i <- [1..n]
                     [(x+i,y+n-i),(x+i-n,y+i),(x-i,y+i-n),(x+n-i,y-i)]

main = do
  nbs <- return . M.fromListWith (++) . (>>= readNode) . lines =<< getContents
  let layers prev front = front: layers front ((nub . sort $ front >>= (nbs M.!)) \\ prev)
  let corners = M.keys $ M.filter ((== 2) . length) nbs
  let [center] = layers [] corners !! (floor . sqrt . fromIntegral $ M.size nbs - 1)
  print center
  let locate sats trgt = let satDists = map (\sat -> fromJust . findIndex (sat `elem`) $ layers [] [trgt]) (map fst sats)
                         in foldl1 intersect . zipWith diamond (map snd sats) $ satDists
  let sats0 = [(1,(47,30)), (2,(29,59)), (3,(56,35))] :: [(Int, (Int,Int))]
  let coordinate prev sats = let { satId' = (nub . sort $ 2026 : (map fst sats >>= (nbs M.!))) \\ prev; sats' = [(nd,coord) | nd <- satId', let (coord:alts) = locate sats nd, null alts] } in sats: coordinate (map fst sats++prev) sats'
  print . msum . map (lookup 2026) $ coordinate [] sats0
