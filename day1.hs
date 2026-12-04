import Data.ByteString qualified as BS
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IM
import Data.List (sortOn)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8)

ins :: FilePath -> IO [Int]
ins p = fmap (read . T.unpack) . T.lines . decodeUtf8 <$> BS.readFile p

main :: IO ()
main = do
    ls <- ins "input/day1.txt"
    let counts = foldl' (\m v -> IM.insertWith (+) v 1 m) mempty ls
        sorted = fmap fst . sortOn snd $ IM.toList counts
        tops = take 3 $ reverse sorted
        answer1 = product tops
    print answer1
    let bottoms = take 3 sorted
        answer2 = product bottoms
    print answer2
