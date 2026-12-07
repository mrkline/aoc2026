{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.IntMap (IntMap)
import Data.IntMap qualified as IM
import Data.IntSet (IntSet)
import Data.IntSet qualified as IS
import Data.List (find, sortOn, transpose, unfoldr)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8)

type Adjacency = IntMap IntSet

merge :: [Adjacency] -> Adjacency
merge = foldl' (IM.unionWith IS.union) mempty

firstCorner :: Adjacency -> Int
firstCorner = head . IM.keys . IM.filter (\e -> IS.size e <= 2)

laydown :: Adjacency -> [[Int]]
laydown a = do
    let corner = firstCorner a
        startEdges = IS.toList $ a IM.! corner
    -- This is the only time we can do this: pick an arbitrary edge
    -- of the corner as "right". Rotating the final result is fine.
    case startEdges of
        [rightNode, _downNode] -> let
            (firstRowNoCorner, seen) = fillFirstRow a rightNode (IS.singleton corner)
            firstRow = corner : firstRowNoCorner :: [Int]
            in firstRow : otherRows a seen firstRow
        _ -> error $ "not in the starting corner"

-- If we're in the first row and not the top-left corner,
-- v should have 1-2 unseen edges, right and down.
-- If 1, we're at the end of the row (only unplaced is down).
-- If 2, consider a and b:
--
-- R - v - a - ?
-- |   |   |
-- ? - b - ?
--     |
--     ?
-- "right" is the one with fewer edges.
fillFirstRow :: Adjacency -> Int -> IntSet -> ([Int], IntSet)
fillFirstRow a v seen = let
    candidates = (a IM.! v) `IS.difference` seen
    in case IS.size candidates of
        1 -> ([v], IS.insert v seen) -- End of row
        2 -> let
            candList = IS.toList candidates
            byNeighbors = sortOn (\c -> IS.size $ a IM.! c) candList
            rightNode = head byNeighbors
            in first (v :) $ fillFirstRow a rightNode (IS.insert v seen)
        _ -> error "wat: unexpected neighbors in first row"

-- From there, (x, y + 1) is the unvisited edge of (x, y).
-- Just gotta traverse the previous row
otherRows :: Adjacency -> IntSet -> [Int] -> [[Int]]
otherRows a seen firstRow = unfoldr step (seen, firstRow) where
    below :: IntSet -> Int -> Maybe Int
    below s p = case IS.toList ((a IM.! p) `IS.difference` s) of
        [] -> Nothing
        [b] -> Just b
        _ -> error "cats and dogs living together... mass hysteria"

    step :: (IntSet, [Int]) -> Maybe ([Int], (IntSet, [Int]))
    step (s, prevRow) = do
        thisRow <- traverse (below s) prevRow
        pure (thisRow, (s `IS.union` IS.fromList thisRow, thisRow))


parse :: Text -> Adjacency
parse t = let
    (lt, r) = T.breakOn "-" t
    l = read $ T.unpack lt
    rs = read . T.unpack <$> T.splitOn "," (T.tail r)
    lToRs = (l, IS.fromList rs)
    rsToL = fmap (, IS.singleton l) rs
    in IM.fromList (lToRs : rsToL)

ins :: FilePath -> IO [Adjacency]
ins p = fmap parse . T.lines . decodeUtf8 <$> BS.readFile p

{-
draw :: [[Int]] -> String
draw rows = let
    maxVal = maximum . concat $ rows
    maxValLen = length $ show maxVal
    pad :: Int -> String
    pad s = let ss = show s in replicate (maxValLen - length ss) ' ' ++ ss
    in intercalate "\n" $ rows <&> \row -> intercalate " " $ fmap pad row
-}

dims :: [[Int]] -> (Int, Int)
dims rows = (length $ head rows, length rows)

look :: Int -> Int -> [[Int]] -> Int
look x y rows = (rows !! y) !! x

middle :: [[Int]] -> Int
middle rows = look midX midY rows where
    (maxX, maxY) = dims rows
    midX = maxX `div` 2
    midY = maxY `div` 2

spinsAndFlips :: [[[Int]] -> [[Int]]]
spinsAndFlips = [
    id, -- upright
    transpose . reverse, -- 90 degrees
    reverse . map reverse, -- 180 degrees
    reverse . transpose, -- 270 degrees
    reverse, -- top <-> bottom
    map reverse, -- left <-> right>
    transpose, -- diagonal
    reverse . map reverse . transpose -- other diagonal
    ]

-- Sweet Jesus there's an arbitrary offset to all the coords
rightOrientation :: [[Int]] -> Bool
rightOrientation rows = let
    (ax, ay) = findCoord rows 1
    (bx, by) = findCoord rows 2
    (cx, cy) = findCoord rows 3
    in (bx - ax, by - ay) == (29 - 47, 59 - 30) &&
       (cx - ax, cy - ay) == (56 - 47, 35 - 30)

withCoords :: [[Int]] -> [(Int, Int, Int)]
withCoords rows = [(x, y, v) | (y, row) <- zip [0..] rows, (x, v) <- zip [0..] row]

findCoord :: [[Int]] -> Int -> (Int, Int)
findCoord haystack needle = case find (\(_, _, v) -> v == needle) (withCoords haystack) of
    Just (x, y, _) -> (x, y)
    Nothing -> error "where is it?"

main :: IO ()
main = do
    a <- merge <$> ins "input/day6.txt"
    let res = laydown a
    -- putStrLn $ draw res
    -- putStrLn ""
    print $ middle res
    let orientations = fmap ($ res) spinsAndFlips
        winner = head $ filter rightOrientation orientations
        (x1, y1) = findCoord winner 1
        (offX, offY) = (47 - x1, 30 - y1)
        applyOffset (x, y) = (x + offX, y + offY)
    print . applyOffset $ findCoord winner 2026
