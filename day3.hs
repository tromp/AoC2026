import Data.Array

n = 141  -- day3.input is n x n chars

main = do
  ar <- return . listArray ((0,0),(n-1,n-1)) . filter (/= '\n') =<< getContents
  let pl ndy = print $ length [ () | dx<-[1..n-1], dy<-[0..ndy-1], x <- [dy..n-1-dx], y <- [0..n-1-dx-dy],
                 ar!(y,x)=='#' && ar!(y+dy,x+dx)=='#' && ar!(y+dx,x-dy)=='#' && ar!(y+dx+dy,x+dx-dy)=='#']
  pl 1
  pl n
