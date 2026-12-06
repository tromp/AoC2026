import Data.List
import Data.Maybe
import Data.List.Split
import qualified Data.Map.Strict as M

readNode :: String -> [(Int, [Int])]
readNode s = (node, nbs): map (, [node]) nbs where (node:nbs) = map read $ splitOneOf "-," s

diamond (x,y) n = do i <- [1..n]
                     [(x+i,y+n-i),(x+i-n,y+i),(x-i,y+i-n),(x+n-i,y-i)]

main = do
  nbs <- return . M.fromListWith (++) . (>>= readNode) . lines =<< getContents
  let layers prev front = front: layers front ((nub . sort $ front >>= (nbs M.!)) \\ prev)
  let corners = M.keys $ M.filter ((== 2) . length) nbs
  print . head $ layers [] corners !! (floor . sqrt . fromIntegral $ M.size nbs - 1)
  let dists = map (\node -> fromJust $ findIndex (node `elem`) (layers [] [2026])) [1..3]
  print . foldl1 intersect $ zipWith diamond [(47,30), (29,59), (56,35)] dists

{--
                     /         /                                             \       \
30                  <         /                  1                            >       \
                     \       /                                               /         \
                      \     /                                               /           \
                       \   /                                               /             \
                        \ /                                               /               \
35                       v                                3              /                 >
                          \                                             /                 /
                           \                                           /                 /
                            \                                         /                 /
                             \                                       /                 /
                              \                                     /                 /
                               ^                                   /                 /
                              / \                                 /                 /
                             /   \                               /                 /
                            /     \                             /                 /
                           /       \                           /                 /
                          /         \                         /                 /
                         /           \                       /                 /
                        /             \                     /                 /
                       /               \                   /                 /
                      /                 \                 /                 /
                     /                   \               /                 /
                    /                     \             /                 /
                   /                       \           /                 /
                  /                         \         /                 /
                 /                           \       /                 /
                /                             \     /                 /
               /                               *   /                 /
              /                                 \ /                 /
59           <                 2                 X                 /
              \                                 / \               /
               \                               /   \             /
                \                             /     \           /
                 \                           /       \         /
                  \                         /         \       /
                   \                       /           \     /
                    \                     /             \   /
                     \                   /               \ /
                      \                 /                 v
                       \               /







--}
