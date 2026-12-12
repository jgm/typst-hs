{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Exception (evaluate)
import Control.Monad (forM)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (getCurrentTime)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory,
                         setCurrentDirectory)
import System.Environment (lookupEnv)
import System.FilePath (takeExtension, (</>))
import Test.Tasty.Bench
import Typst.Evaluate (evaluateTypst)
import Typst.Parse (parseTypst)
import Typst.Syntax (Markup)
import qualified Data.Map as M
import Typst.Types (Arguments (..), Content (..), Operations (..), Val (..))

operations :: Operations IO
operations = Operations
  { loadBytes = BS.readFile
  , currentUTCTime = getCurrentTime
  , lookupEnvVar = lookupEnv
  , checkExistence = doesFileExist
  }

-- | Benchmarks parsing and evaluation of the test corpus.
main :: IO ()
main = do
  setCurrentDirectory "test"
  paths <- findTypFiles "typ"
  inputs <- forM paths $ \fp -> (,) fp . TE.decodeUtf8 <$> BS.readFile fp
  -- skip tests that are expected to fail, and cyclic imports (as the
  -- test suite does)
  let skip t = any (`T.isInfixOf` t) ["// Error", "cycle1.typ", "cycle2.typ"]
  let inputs' = filter (not . skip . snd) inputs
  let parsed = [ (fp, ms) | (fp, t) <- inputs', Right ms <- [parseTypst fp t] ]
  -- force parsing before benchmarking evaluation
  _ <- evaluate (length (show parsed))
  defaultMain
    [ bench "parse" $ nf (map (either (const 0) length . uncurry parseTypst)) inputs'
    , bench "eval" $ nfIO (mapM evalOne parsed)
    ]

evalOne :: (FilePath, [Markup]) -> IO Int
evalOne (fp, ms) =
  either (const 0) contentSize <$> evaluateTypst operations [] fp ms

-- | Force evaluated content (more cheaply than 'show' would).
contentSize :: Content -> Int
contentSize (Txt t) = T.length t
contentSize (Lab t) = T.length t
contentSize (Elt _ _ fields) = 1 + sum (map valSize (M.elems fields))

valSize :: Val -> Int
valSize (VContent cs) = sum (fmap contentSize cs)
valSize (VString t) = T.length t
valSize (VArray v) = sum (fmap valSize v)
valSize (VDict m) = sum (fmap valSize m)
valSize (VTermItem t d) = sum (fmap contentSize t) + sum (fmap contentSize d)
valSize (VArguments args) = sum (map valSize (positional args)) +
                            sum (fmap valSize (named args))
valSize v = v `seq` 1

findTypFiles :: FilePath -> IO [FilePath]
findTypFiles dir = do
  entries <- map (dir </>) <$> listDirectory dir
  fmap concat . forM entries $ \e -> do
    isDir <- doesDirectoryExist e
    if isDir
      then findTypFiles e
      else pure [e | takeExtension e == ".typ"]
