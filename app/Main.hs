module Main where

import System.Environment (getArgs)

import qualified Data.Array as A
import Data.Array ((!))

import qualified Data.Map.Strict as M

import Data.Char (isAscii, isLetter, isLower, toLower)
import Data.List (foldl', minimumBy)
import Data.List.Split (splitOn)
import Data.Maybe (mapMaybe)
import Data.Ord (comparing)

--------------------------------------------------------------------------------
-- Config / shared helpers

entropyFile :: FilePath
entropyFile = "entropy.txt"

inputWiki :: FilePath
inputWiki = "enwiki-2023-04-13.txt"

minCount :: Int
minCount = 50

log2 :: Double -> Double
log2 = logBase 2

--------------------------------------------------------------------------------
-- Part I: PREPARE (enwiki -> entropy.txt)

parseLine :: String -> Maybe (String, Int)
parseLine s =
  case break (== ' ') s of
    (w, ' ' : rest) ->
      case reads rest of
        [(n, _)] -> Just (w, n)
        _        -> Nothing
    _ -> Nothing

asciiOnly :: String -> Bool
asciiOnly = all isAscii

-- conversion will happen here 
lineToMaps :: (String, Int) -> [M.Map String Int]
lineToMaps (w, n)
  | not (asciiOnly w) = []
  | otherwise =
      let parts     = splitOn "-" w
          normalize = map toLower . filter isLetter
          subs      = filter (not . null) (map normalize parts)
      in map (\sub -> M.singleton sub n) subs

runPrepare :: IO ()
runPrepare = do
  raw <- readFile inputWiki
  let countMap =
        foldl' (M.unionWith (+)) M.empty
          (concatMap lineToMaps (mapMaybe parseLine (lines raw)))

      countMap' = M.filter (>= minCount) countMap
      total     = fromIntegral (sum (M.elems countMap'))

      entMap =
        M.map
          (\c ->
             let p = fromIntegral c / total
             in -log2 p
          )
          countMap'

      outLines =
        [ w ++ " " ++ show e
        | (w, e) <- M.toAscList entMap
        ]

  writeFile entropyFile (unlines outLines)
  putStrLn "entropy.txt generated."



parseEntropyLine :: String -> Maybe (String, Double)
parseEntropyLine s =
  case break (== ' ') s of
    (w, ' ' : rest) ->
      case reads rest of
        [(x, _)] -> Just (w, x)
        _        -> Nothing
    _ -> Nothing

loadEntropy :: IO (M.Map String Double, Int)
loadEntropy = do
  raw <- readFile entropyFile
  let pairs  = mapMaybe parseEntropyLine (lines raw)
      dict   = M.fromAscList pairs
      maxLen = maximum (map length (M.keys dict))
  pure (dict, maxLen)

cleanMessage :: String -> String
cleanMessage = filter isLower

segmentMessage :: M.Map String Double -> Int -> String -> [String]
segmentMessage dict maxLen msg =
  let n = length msg

      wordEntropy :: String -> Double
      wordEntropy w =
        case M.lookup w dict of
          Just e  -> e
          Nothing -> 1/0  

      penalty :: String -> Double
      penalty w
        | length w == 1 && w /= "a" && w /= "i" = 5.0
        | otherwise = 0.0

      -- here is where i will get all the dict 
      candidatesAt :: Int -> [(String, Int)]  -- (word, len)
      candidatesAt i =
        [ (w, len)
        | len <- [1 .. min maxLen (n - i)]
        , let w = take len (drop i msg)
        , M.member w dict
        ]

      -- here i will make the table from the back
      (_dpCost, dpWord) =
        let (costAssocs, wordAssocs) =
              foldl' step ([(n, 0)], [(n, "")]) [n - 1, n - 2 .. 0]

            step (costA, wordA) i =
              let costArr = A.array (0, n) costA
                  cs      = candidatesAt i
              in if null cs
                 then error ("No dictionary word here" ++ show i
                             ++ " next to: " ++ take 40 (drop i msg))
                 else
                   let (bestCost, bestWord) =
                         minimumBy (comparing fst)
                           [ (wordEntropy w + penalty w + costArr ! (i + len), w)
                           | (w, len) <- cs
                           ]
                   in ( (i, bestCost) : costA
                      , (i, bestWord) : wordA
                      )

            costArrFinal = A.array (0, n) costAssocs
            wordArrFinal = A.array (0, n) wordAssocs
        in (costArrFinal, wordArrFinal)

      
      go i
        | i == n    = []
        | otherwise =
            let w = dpWord ! i
            in if null w
               then error ("no word here " ++ show i)
               else w : go (i + length w)

  in go 0

wrap60Words :: [String] -> String
wrap60Words = unlines . go 0 []
  where
    go _ cur [] =
      [unwords (reverse cur) | not (null cur)]
    go k cur (w : ws)
      | null cur =
          go (length w) [w] ws
      | k + 1 + length w <= 60 =
          go (k + 1 + length w) (w : cur) ws
      | otherwise =
          unwords (reverse cur) : go (length w) [w] ws

runSegment :: FilePath -> FilePath -> IO ()
runSegment inFile outFile = do
  (dict, maxLen) <- loadEntropy
  raw <- readFile inFile
  let msg = cleanMessage raw
      ws  = segmentMessage dict maxLen msg
  writeFile outFile (wrap60Words ws)
  putStrLn "finished"


main :: IO ()
main = do
  args <- getArgs
  case args of
    ["prepare"] ->
      runPrepare
    ["segment", inFile, outFile] ->
      runSegment inFile outFile
    _ -> do
      putStrLn "Usage:"
      putStrLn "  cabal run pa4-ryanmichauduc -- prepare"
      putStrLn "  cabal run pa4-ryanmichauduc -- segment input.dec output.txt"