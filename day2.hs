import Data.ByteString qualified as BS
import Data.ByteString.Internal (w2c)
import Data.List (elemIndex, sortOn)
import Data.Maybe
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Ord (Down (..))

ins :: FilePath -> IO String
ins p = init . fmap w2c . BS.unpack <$> BS.readFile p

path :: [Char]
path = cycle "roygbv"

dist :: Char -> [Char] -> (Int, [Char])
dist goto s = (idx, next) where
    -- Skip over the current guy, so we advance at least 1.
    idx = 1 + fromMaybe (error "wat") (elemIndex goto (tail s))
    next = drop idx s

step :: (Int, [Char]) -> Char -> (Int, [Char])
step (!traveled, s) c = (traveled + went, next) where
    (went, next) = dist c s

run1 :: String -> Int
run1 prog = fst $ foldl' step (0, path) prog

type Presses = Map Char Int

press :: Map Char Int -> Char -> Map Char Int
press m c = case m M.!? c of
    Just 1 -> M.delete c m
    Just v -> M.insert c (v - 1) m
    Nothing -> error "wat"

stepFurthest :: (Int, [Char], Presses) -> (Int, [Char], Presses)
stepFurthest (!traveled, s, ps)
    | M.null ps = (traveled, s, ps)
    | otherwise = let
        -- What keys can we still press?
        options = M.keys ps :: [Char]
        -- How far would each go?
        dists = fmap (\o -> (o, dist o s)) options :: [(Char, (Int, [Char]))]
        -- Pick the one that goes furthest.
        best = head $ sortOn (Down . \(_, (i, _)) -> i) dists
        (shouldPress, (went, next)) = best
        in stepFurthest (traveled + went, next, press ps shouldPress)

main :: IO ()
main = do
    is <- ins "input/day2.txt"
    print $ run1 is
    let keys = foldl' (\m v -> M.insertWith (+) v 1 m) mempty is :: Presses
        (answer2, _, _) = stepFurthest (0, path, keys)
    print answer2
