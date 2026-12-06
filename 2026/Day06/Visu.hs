import AOC.Cli (defaultUsage, getDefaultFlags)
import AOC.Image (upScale)
import AOC.Runtime (printRuntime)
import Codec.Picture
import Control.Monad (when)
import Data.List
import Data.List.Extra
import Data.Map (Map)
import Data.Map qualified as M
import Data.Maybe
import Data.Set (Set)
import Data.Set qualified as S
import Debug.Trace
import System.Environment (getArgs)

generate :: String -> Image PixelRGB8
generate input = generateImage (\x y -> pixel (x + 25, y + 19)) (length (head m) - 30) (length m - 26)
  where
    (_ : m) = lines input

    pixel (30, 47) = PixelRGB8 0 0 255
    pixel (59, 29) = PixelRGB8 0 255 0
    pixel (35, 56) = PixelRGB8 255 0 0
    pixel (x, y)
      | (x, y) == (50, 33) && c == '1' = PixelRGB8 255 255 0
      | c == '0' = PixelRGB8 0 0 0
      | c == '1' = PixelRGB8 255 255 255
      | otherwise = error (show c)
      where
        c = ((m !! (y - 1)) !! (x - 1))

main :: IO ()
main = do
  [file] <- getArgs
  content <- readFile file
  let matrices = splitOn "\n\n" content

  let res = writeGifAnimation "out.gif" 1 LoopingForever $ map (upScale 5 . generate) matrices
  case res of
    Left s -> putStrLn s
    Right io -> io

-- To add to the .cabal to use
{-
executable 2026-d02-visu
    import:           warnings
    hs-source-dirs:   .

    main-is:          ./2026/Day06/Visu.hs

    build-depends:    time,
                      containers,
                      base,
                      extra,
                      JuicyPixels,
                      AOC,
                      AOC2025,
                      AOC2026

    default-language: GHC2021
-}
