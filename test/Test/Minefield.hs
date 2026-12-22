{-# LANGUAGE BangPatterns #-}

-- | Fixed corpus test suite from Nicolas Seriot's
-- "Parsing JSON is a Minefield" (https://github.com/nst/JSONTestSuite).
--
-- Runs all 318 files in @reference/JSONTestSuite/test_parsing/@:
--   * @y_*.json@ (95 files)  — MUST be accepted by both SIMD and SWAR backends
--   * @n_*.json@ (188 files) — MUST be rejected by both SIMD and SWAR backends
--   * @i_*.json@ (35 files)  — implementation-defined: MUST terminate cleanly
--                              without throwing, and SIMD/SWAR must agree
module Test.Minefield
  ( minefieldTests
  ) where

import Control.Exception (SomeException, evaluate, try)
import qualified Data.ByteString as BS
import Data.Either (isLeft)
import Data.Talos
import Data.Talos.Internal.Scan (indexBuffer)
import Data.Talos.OnDemand (runDecoder)
import Data.List (isPrefixOf, sort)
import System.Directory (doesDirectoryExist, listDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

corpusDir :: FilePath
corpusDir = "reference/JSONTestSuite/test_parsing"

decodeWithBackend :: ScanBackend -> BS.ByteString -> Either JsonError JsonValue
decodeWithBackend backend bs =
  let !pb = fromByteString bs
  in case indexBuffer backend pb of
       Left e     -> Left (ScanFailure e)
       Right idxs -> runDecoder pb idxs decodeValue

minefieldTests :: IO TestTree
minefieldTests = do
  exists <- doesDirectoryExist corpusDir
  if not exists
    then do
      mCi <- lookupEnv "CI"
      case mCi of
        Just "true" ->
          pure $ testCase "JSONTestSuite corpus present in CI" $
            assertFailure ("CI=true but " ++ corpusDir ++ " is missing")
        _ ->
          pure $ testGroup "JSONTestSuite (skipped: external reference/JSONTestSuite not present)" []
    else do
      files <- sort <$> listDirectory corpusDir
      let yFiles = filter ("y_" `isPrefixOf`) files
          nFiles = filter ("n_" `isPrefixOf`) files
          iFiles = filter ("i_" `isPrefixOf`) files
      pure $ testGroup "JSONTestSuite (Parsing JSON is a Minefield)"
        [ testGroup ("y_* MUST accept (" ++ show (length yFiles) ++ " files)")
            (map mkYTest yFiles)
        , testGroup ("n_* MUST reject (" ++ show (length nFiles) ++ " files)")
            (map mkNTest nFiles)
        , testGroup ("i_* implementation-defined (" ++ show (length iFiles) ++ " files)")
            (map mkITest iFiles)
        ]

mkYTest :: FilePath -> TestTree
mkYTest name = testCase name $ do
  bs <- BS.readFile (corpusDir </> name)
  let rSimd = decodeWithBackend SimdBackend bs
      rSwar = decodeWithBackend SwarBackend bs
  assertEqual "SIMD and SWAR must agree" rSimd rSwar
  case rSimd of
    Right _  -> pure ()
    Left err -> assertFailure $ "Expected ACCEPT for " ++ name ++ ", got error: " ++ show err

mkNTest :: FilePath -> TestTree
mkNTest name = testCase name $ do
  bs <- BS.readFile (corpusDir </> name)
  res <- try @SomeException $ do
    rSimd <- evaluate (decodeWithBackend SimdBackend bs)
    rSwar <- evaluate (decodeWithBackend SwarBackend bs)
    pure (rSimd, rSwar)
  case res of
    Left exc -> assertFailure $ "Parser threw exception on " ++ name ++ ": " ++ show exc
    Right (rSimd, rSwar) -> do
      assertEqual "SIMD and SWAR must agree" (isLeft rSimd) (isLeft rSwar)
      case rSimd of
        Left _    -> pure ()
        Right val -> assertFailure $ "Expected REJECT for " ++ name ++ ", but accepted: " ++ show val

mkITest :: FilePath -> TestTree
mkITest name = testCase name $ do
  bs <- BS.readFile (corpusDir </> name)
  res <- try @SomeException $ do
    rSimd <- evaluate (decodeWithBackend SimdBackend bs)
    rSwar <- evaluate (decodeWithBackend SwarBackend bs)
    pure (rSimd, rSwar)
  case res of
    Left exc -> assertFailure $ "Parser threw exception on " ++ name ++ ": " ++ show exc
    Right (rSimd, rSwar) ->
      assertBool ("SIMD and SWAR must agree on " ++ name) (rSimd == rSwar)
