import Data.List

foo 'o' = 1
foo 'y' = 2
foo 'g' = 3
foo 'b' = 4
foo 'v' = 5
foo 'r' = 6

step i j = if j<=i then 6+j-i else j-i

main = do
  ways <- return . map foo =<< getContents
  print . sum $ zipWith step (0:ways) ways
  let rways = reverse . sort $ ways
  print . sum $ zipWith step (0:rways) rways
