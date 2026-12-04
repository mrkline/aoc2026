{-# LANGUAGE TupleSections #-}
import Data.ByteString qualified as BS
import Data.List
import Data.Set (Set)
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8)

type Forest = Set (Int, Int)

parse :: String -> Forest
parse i = go mempty (0, 0) i where
    go f _ [] = f
    go !f (!y, !x) ('.' : is) = go f (y, x + 1) is
    go !f coord@(!y, !x) ('#' : is) = go (S.insert coord f) (y, x + 1) is
    go !f (!y, _) ('\n' : is) = go f (y + 1, 0) is
    go _ _ (_ : _) = error "wat"

ins :: FilePath -> IO Forest
ins p = parse . T.unpack . decodeUtf8 <$> BS.readFile p

rows :: Forest -> [[(Int, Int)]]
rows f = go (S.toAscList f) where
    go [] = []
    go (c@(y, _) : cs) = let
        (sameRow, rest) = span (\(r, _) -> r == y) cs
        in (c : sameRow) : go rest

pairsInRow :: [a] -> [(a, a)]
pairsInRow [] = []
pairsInRow (x : xs) = fmap (x,) xs ++ pairsInRow xs

isSide :: Forest -> (Int, Int) -> (Int, Int) -> Bool
isSide f a@(y1, x1) b@(y2, x2)
    | y1 /= y2 = error "wat: not in a row"
    | x1 == x2 = error "wat: same point"
    | S.notMember a f || S.notMember b f = error "wat: not in forest"
    | otherwise = S.member (y1 + s, x1) f && S.member (y1 + s, x2) f where
        s = x2 - x1

isSide' :: Forest -> (Int, Int) -> (Int, Int) -> Int
isSide' f a b = if isSide f a b then 1 else 0

squaresInRow :: Forest -> [(Int, Int)] -> Int
squaresInRow f row = sum squares where
    pairs = pairsInRow row
    squares = uncurry (isSide' f) <$> pairs :: [Int]


-- Only keep quadrant 4. Previous rows are already consumed.
slants :: (Int, Int) -> [(Int, Int)] -> [(Int, Int)]
slants (_, x) cs = filter (\(_, cx) -> x < cx) cs

-- isSide, including slanted sides
-- Are a and b corners of a square abcd, e.g.
-- .a....
-- .....b
-- ......
-- ......
-- c.....
-- ....d.
isSlantedSide :: Forest -> (Int, Int) -> (Int, Int) -> Bool
isSlantedSide f a@(y1, x1) b@(y2, x2)
    | a == b = error "wat: same point"
    | S.notMember a f || S.notMember b f = error "wat: not in forest"
    | otherwise = S.member (rotate a) f && S.member (rotate b) f where
        dx = x2 - x1
        dy = y2 - y1
        -- The given coordinate + (dy, dx), but rotated 90 degrees clockwise
        rotate (i, q) = (i + dx, q - dy)

isSlantedSide' :: Forest -> (Int, Int) -> (Int, Int) -> Int
isSlantedSide' f a b = if isSlantedSide f a b then 1 else 0

slantedSquaresAt :: Forest -> [(Int, Int)] -> Int
slantedSquaresAt _ [] = 0
slantedSquaresAt f (c : cs) = sum $ squares where
    pairs = (c,) <$> slants c cs
    squares = uncurry (isSlantedSide' f) <$> pairs

main :: IO ()
main = do
    f <- ins "input/day3.txt"
    let r = rows f
    print . sum $ squaresInRow f <$> r
    print . sum $ slantedSquaresAt f <$> (tails $ S.toAscList f)
