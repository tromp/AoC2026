import Data.List
import Data.Maybe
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
  let locate satId satCoord trgt = let satDists = map (\sat -> fromJust . findIndex (sat `elem`) $ layers [] [trgt]) satId
                                   in foldl1 intersect . zipWith diamond satCoord $ satDists
  let (satId0, satCoord0) = ([1..3], [(47,30), (29,59), (56,35)]) :: ([Int], [(Int,Int)])
  print satCoord0
  let satId1 = satId0 >>= (nbs M.!)
  print satId1
  let sat1 = map (locate satId0 satCoord0) satId1
  mapM_ print $ sat1

{--
[(29,41),(30,42),(31,43),(32,44),(33,45),(34,46),(35,47),(36,48),(37,49),(38,50),(39,51),(40,52),(41,53),(42,54),(43,55),(44,56), (45,57), (46,58),(47,59)]
30                  <         /                  1                            >       \
                     \       /                                               /         \
                      \     /                                               /           \
                       \   /                                               /             \
                        \ /                                               /               \
35                       v     0                          3              /                 >
                          \     \                                       /                 /
                           \     \                                     /                 /
                            \     \                                   /                 /
                             \     \                                 /                 /
                              \     \                               /                 /
41                             ^     \                             /                 /
                              / \     \                           /                 /
                             /   \     \                         /                 /
                            /     \     \                       /                 /
                           /       \     \                     /                 /
                          /         \     \                   /                 /
                         /           \     \                 /                 /
                        /             \     \               /                 /
                       /               \     \             /                 /
                      /                 \     \           /                 /
                     /                   \     \         /                 /
                    /                     \     \       /                 /
53                 /                       \     0     /                 /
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
