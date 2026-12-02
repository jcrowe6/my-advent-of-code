import Control.Exception (IOException, catch)
import Data.IntMap qualified as IntMap
import Data.List (sortOn)
import Data.Ord (Down (Down))
import System.CPUTime (getCPUTime)
import System.Environment (getArgs)
import Text.Printf (printf)

secArgPlusOne x y = y + 1

counter :: [Int] -> IntMap.IntMap Int
counter = foldr (\x -> IntMap.insertWith secArgPlusOne x 1) IntMap.empty

productTop3Counts :: IntMap.IntMap Int -> Int
productTop3Counts = product . take 3 . map fst . sortOn (Down . snd) . IntMap.toList

main :: IO ()
main =
  do
    args <- getArgs
    case args of
      [] -> putStrLn "Usage: runhaskell solver_template.hs <input_filename>"
      (inputFilename : _) -> do
        startTime <- getCPUTime

        -- Read input file line by line
        content <- readFile inputFilename
        let linesOfInput = lines content

        -- Solve
        let intList :: [Int] = map read linesOfInput
        let solution = productTop3Counts $ counter intList

        endTime <- getCPUTime
        let elapsedSeconds = fromIntegral (endTime - startTime) / 1e12 :: Double

        print solution
        putStrLn $ printf "%.6fs" elapsedSeconds
    `catch` handleIOError
  where
    handleIOError :: IOException -> IO ()
    handleIOError e = putStrLn $ "Error reading file: " ++ show e
