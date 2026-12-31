{-# LANGUAGE OverloadedStrings #-}

-- Test suite for the gh-rest-client (custom.gh-rest connector).
-- Split by subject into sibling modules; this module only
-- aggregates the lists and runs the harness.

module Main (main) where

import Control.Monad (forM_, unless)
import System.Exit (exitFailure)

import TestSupport (Outcome (..), TestCase)
import RegistryTests (registryTests)
import CoreTests (coreTests)
import CredentialTests (credentialTests)
import LogsTests (logsTests)
import PropertyTests (propertyTests)
import ClientTests (clientTests)

tests :: [TestCase]
tests = registryTests ++ coreTests ++ credentialTests ++ logsTests ++ propertyTests

main :: IO ()
main = do
  dynamic <- clientTests
  let allTests = tests ++ dynamic
  results <- mapM runTest allTests
  let failures = [name | (name, Just _) <- results]
  forM_ results $ \(name, failure) -> case failure of
    Nothing -> putStrLn ("PASS " ++ name)
    Just msg -> putStrLn ("FAIL " ++ name ++ ": " ++ msg)
  putStrLn (show (length allTests - length failures) ++ "/" ++ show (length allTests) ++ " tests passed")
  unless (null failures) exitFailure
  where
    runTest (name, action) = do
      outcome <- action
      pure $ case outcome of
        Pass -> (name, Nothing)
        Fail msg -> (name, Just msg)
