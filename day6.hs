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

solve nbs = let
    layers prev front = front: layers front ((nub . sort $ front >>= (nbs M.!)) \\ prev)
    corners = M.keys $ M.filter ((== 2) . length) nbs
    [center] = layers [] corners !! (floor . sqrt . fromIntegral $ M.size nbs - 1)
    locate sats trgt = foldl1 intersect . zipWith diamond (map snd sats) $ satDists where
       satDists = map (\sat -> fromJust . findIndex (sat `elem`) $ layers [] [trgt]) (map fst sats)
    coordinate prev sats = sats: coordinate (map fst sats++prev) sats' where
      satId' = (nub . sort $ 2026 : (map fst sats >>= (nbs M.!))) \\ prev
      sats' = [(nd,coord) | nd <- satId', let (coord:alts) = locate sats nd, null alts]
  in (center, msum . map (lookup 2026) $ coordinate [] [(1,(47,30)), (2,(29,59)), (3,(56,35))])

main = print . solve . M.fromListWith (++) . (>>= readNode) . lines =<< getContents
