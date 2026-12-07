{-# LANGUAGE OverloadedStrings #-}
import Control.Monad
import Control.Monad.Trans.State.Strict
import Data.ByteString qualified as BS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.List (uncons)
import Data.Maybe
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8)
import Linear.V2

type Coordinate = V2 Int

data Instruction
    = Absolute !Coordinate
    | Relative !Coordinate !Text
    | Between !Text !Text
    deriving (Show)

coordinateOf :: Map Text Coordinate -> Instruction -> Maybe Coordinate
coordinateOf _ (Absolute c) = Just c
coordinateOf locs (Relative c from) = do
    f <- locs M.!? from
    pure $ f + c
coordinateOf locs (Between from to) = do
    f <- locs M.!? from
    t <- locs M.!? to
    pure $ fmap (`div` 2) $ f + t

resolve :: Map Text Instruction -> Text -> State (Map Text Coordinate) ()
resolve ins k = do
    s <- get
    unless (M.member k s) $ case ins M.!? k of
        Just (Absolute c) -> modify' (M.insert k c)
        Just r@(Relative _ from) -> do
            resolve ins from
            s' <- get
            case coordinateOf s' r of
                Just v -> modify' (M.insert k v)
                Nothing -> pure ()
        Just b@(Between from to) -> do
            resolve ins from
            resolve ins to
            s' <- get
            case coordinateOf s' b of
                Just v -> modify' (M.insert k v)
                Nothing -> pure ()
        Nothing -> pure () -- There's some missing references, fun!

resolveAll' :: Map Text Instruction -> State (Map Text Coordinate) ()
resolveAll' ins = mapM_ (resolve ins) $ M.keys ins

resolveAll :: Map Text Instruction -> Map Text Coordinate
resolveAll ins = execState (resolveAll' ins) mempty

whereIs :: Map Text Instruction -> Text -> Coordinate
whereIs ins thing = case finalLocations M.!? thing of
    Just loc -> loc
    Nothing -> error $ "couldn't find" <> T.unpack thing
    where finalLocations = execState (resolve ins thing) mempty

parse :: Text -> (Text, Instruction)
parse l = let
    toks = T.words l
    (k, rest) = fromJust $ uncons toks
    in case rest of
        ["is", "at", c] -> (k, Absolute $ parseCoord c)
        ["is", c, "from", ref] -> (k, Relative (parseCoord c) ref)
        ["is", "between", f, "and", t] -> (k, Between f t)
        _ -> error $ "bad parse of " <> show toks

parseCoord :: Text -> Coordinate
parseCoord t = V2 f' s' where
    (f, s) = T.breakOn "," $ T.replace "+" "" t
    f' = read $ T.unpack f
    s' = read $ T.unpack $ T.drop 1 s

parseLines :: FilePath -> IO [(Text, Instruction)]
parseLines p = fmap parse . T.lines . decodeUtf8 <$> BS.readFile p

main :: IO ()
main = do
    as <- M.fromList <$> parseLines "input/day7.txt"
    print $ whereIs as "SHOVEL"
