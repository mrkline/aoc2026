{-# LANGUAGE MultiWayIf #-}
import Data.ByteString qualified as BS
import Data.Char (isDigit)
import Data.List (isPrefixOf)
import Data.Ratio
import Data.IntSet (IntSet)
import Data.IntSet qualified as IS
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8)
import Numeric (showOct)

data Op
    = App !Int -- [A]
    | Mul !Int -- [*A]
    | Div !Int -- [/A]
    | Replace !Int !Int -- [A->B]
    | Oct -- [oct]
    | Back -- [bksp]
    deriving (Show)

parse :: String -> Op
parse "[oct]" = Oct
parse "[bksp]" = Back
parse s = let
    afterOpen = drop 1 s
    (fd, afd) = span isDigit afterOpen
    in if
        | afd == "]" -> App $ read fd
        | "*" `isPrefixOf` afd -> let
            d = takeWhile isDigit $ drop 1 afd
            in Mul $ read d
        | "/" `isPrefixOf` afd -> let
            d = takeWhile isDigit $ drop 1 afd
            in Div $ read d
        | "->" `isPrefixOf` afd -> let
            to = takeWhile isDigit $ drop 2 afd
            in Replace (read fd) (read to)
        | otherwise -> error $ "wat: " <> s

applyOne :: Int -> Op -> Int
applyOne 0 (App n) = n
applyOne x (App y) = x * 10 + y
applyOne x (Mul y) = x * y
applyOne x (Div y) = floor $ x % y
applyOne x (Replace from to) = read $ T.unpack r where
    s = T.pack $ show x
    r = T.replace (T.pack $ show from) (T.pack $ show to) s
applyOne x Oct = read $ showOct x ""
applyOne x Back = x `div` 10

apply :: [Op] -> Int
apply = foldl' applyOne 0

perm3 :: forall a. [a] -> [[a]]
perm3 os = apNext $ apNext singletons where
    singletons = fmap (\a -> [a]) os :: [[a]]
    apNext :: [[a]] -> [[a]]
    apNext = concatMap (\x -> fmap (x ++) singletons)

tooBig :: Int -> Bool
tooBig i = length (show i) > 4

pushes :: [Op] -> IntSet
pushes os = go mempty [0] where
    go seen [] = seen
    go seen (i : is)
        | tooBig i || i `IS.member` seen = go seen is
        | otherwise = go (IS.insert i seen) (fmap (applyOne i) os ++ is)

ins :: FilePath -> IO [Op]
ins p = fmap parse . words . T.unpack . decodeUtf8 <$> BS.readFile p

main :: IO ()
main = do
    is <- ins "input/day5.txt"
    print . sum . IS.toList . IS.fromList $ apply <$> perm3 is
    print . sum . IS.toList $ pushes is
