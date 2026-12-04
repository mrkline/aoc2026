import Control.Applicative
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8)
import Data.Vector.Unboxed (Vector)
import Data.Vector.Unboxed qualified as V
import Data.Vector.Unboxed.Mutable qualified as MV

ins :: FilePath -> IO [String]
ins p = fmap T.unpack . T.lines . decodeUtf8 <$> BS.readFile p

type Code = Vector Char

blank :: Int -> Code
blank n = V.replicate n '?'

set :: Int -> Char -> Code -> Maybe Code
set _ '?' c = Just c
set i x c = case c V.!? i of
    Just '?' -> Just $ V.modify (\v -> MV.write v i x) c
    Just y -> if x == y then Just c else Nothing
    _ -> Nothing

setAll :: [(Int, Char)] -> Code -> Maybe Code
setAll [] c = Just c
setAll ((i, x) : rest) c = do
    next <- set (i `mod` V.length c) x c
    setAll rest next

build :: String -> Maybe Code
build bar = let
    possibleLengths = [1 .. (length bar)]
    blanks = blank <$> possibleLengths
    toSet = zip [0..] bar
    in asum $ setAll toSet <$> blanks

smallest :: String -> Int
smallest bar = case build bar of
    Just c -> V.length c
    Nothing -> error "no valid code"

main :: IO ()
main = do
    is <- ins "input/day4.txt"
    print $ sum $ smallest <$> is
    print $ smallest $ mconcat is
