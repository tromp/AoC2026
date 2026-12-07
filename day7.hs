import qualified Data.Map.Strict as M

type XY = (Int, Int)
type MAP = M.Map String XY
type Instr = MAP -> (String, XY)

readXY s = read $ "(" ++ filter (/= '+') s ++ ")"

parse s = case words s of
  [a,"is","at",xy]             -> const (a, readXY xy)
  [a,"is",dxy,"from",b]        -> (\m -> let { (x,y) = m M.! b; (dx,dy) = readXY dxy } in (a, (x+dx,y+dy)))
  [a,"is","between",b,"and",c] -> (\m -> let { (x,y) = m M.! b; (x',y') = m M.! c } in (a, ((x+x') `div` 2, (y+y') `div` 2)))

solve instrs = mp M.! "SHOVEL" where mp = M.fromList $ map ($ mp) instrs

main = print . solve . map parse . lines =<< getContents
