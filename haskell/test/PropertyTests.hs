{-# LANGUAGE OverloadedStrings #-}

module PropertyTests (propertyTests) where

-- Test suite for the gh-rest-client (custom.gh-rest connector).
-- Written BEFORE the implementation (strict TDD): the first run must
-- fail because the GhRest.* modules do not exist yet.
--
-- No test touches the network or a real credential: pure-core tests
-- plus client orchestration over a scripted fake transport.

import Control.Exception (SomeException (..), evaluate, try)
import Data.Aeson (encode, object, (.=))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Test.QuickCheck
  ( Args (..),
    Gen,
    Property,
    Result (..),
    arbitrary,
    elements,
    forAll,
    ioProperty,
    isSuccess,
    listOf1,
    property,
    quickCheckWithResult,
    stdArgs,
    (.&&.),
    (===),
  )
import GhRest.Core (decodeContentsResponse, parseManifest)
import GhRest.Error (ClientError (..))
import GhRest.Registry (lookupToken, mkRepoRef, parseRegistry, unRepoRef)
import TestSupport

-- | Run a QuickCheck property as a harness test case. Failures keep
-- QuickCheck's own report (including the counterexample) as the
-- failure message.
prop :: String -> Property -> TestCase
prop name theProperty = (name, run)
  where
    run = do
      result <- quickCheckWithResult stdArgs {maxSuccess = 200, chatty = False} theProperty
      pure (if isSuccess result then Pass else Fail (resultOutput result))

resultOutput :: Result -> String
resultOutput result = case result of
  Success {} -> ""
  Failure {output = text} -> text
  GaveUp {} -> "QuickCheck gave up"
  NoExpectedFailure {} -> "QuickCheck expected a failure but found none"

-- | One valid 'RepoRef' part: non-empty, with no slash, space, or
-- tab, matching the rule 'mkRepoRef' enforces.
genRepoPart :: Gen Text
genRepoPart = T.pack <$> listOf1 (elements partChars)
  where
    partChars = ['a' .. 'z'] ++ ['A' .. 'Z'] ++ ['0' .. '9'] ++ "-_."

genRepoRefText :: Gen Text
genRepoRefText = do
  owner <- genRepoPart
  name <- genRepoPart
  pure (owner <> "/" <> name)

genBytes :: Gen ByteString
genBytes = BS.pack <$> arbitrary

-- | Parse, render, and re-parse: a valid repository reference
-- round-trips exactly.
propRepoRefRoundTrip :: Property
propRepoRefRoundTrip = forAll genRepoRefText $ \raw ->
  case mkRepoRef raw of
    Left _ -> property False
    Right ref -> unRepoRef ref === raw .&&. mkRepoRef (unRepoRef ref) === Right ref

-- | The base64 codec the Git Data and Contents APIs rely on
-- round-trips arbitrary bytes.
propBase64RoundTrip :: Property
propBase64RoundTrip = forAll genBytes $ \bytes ->
  B64.decode (B64.encode bytes) === Right bytes

-- | A contents-API response carrying base64 content (with the
-- line breaks the API inserts) decodes back to the original bytes
-- through the client's own response parser.
propContentsRoundTrip :: Property
propContentsRoundTrip = forAll genBytes $ \bytes ->
  let encoded = TE.decodeUtf8 (B64.encode bytes)
      withBreaks = T.intercalate "\n" (T.chunksOf 60 encoded)
      body =
        BL.toStrict
          ( encode
              ( object
                  [ "encoding" .= ("base64" :: Text),
                    "content" .= withBreaks
                  ]
              )
          )
   in decodeContentsResponse body === Right bytes

-- | Forcing the result of a total parser over arbitrary input
-- either yields a value or a structured error; it never throws.
neverThrows :: Show a => Either ClientError a -> IO Bool
neverThrows parsed = do
  outcome <- try (evaluate (length (show parsed)))
  pure (case outcome of Left (SomeException _) -> False; Right _ -> True)

propManifestTotal :: Property
propManifestTotal = forAll genBytes $ \bytes ->
  ioProperty (neverThrows (parseManifest bytes))

propRegistryParseTotal :: Property
propRegistryParseTotal = forAll genBytes $ \bytes ->
  ioProperty (neverThrows (parseRegistry bytes))

-- | Against the fixture registry, resolution succeeds only for the
-- one verified repository; every other reference is refused with a
-- 'RegistryProblem' before any credential or network use.
propRegistryRefusal :: Property
propRegistryRefusal = forAll genRepoRefText $ \raw ->
  case (parseRegistry registryJson, mkRepoRef raw) of
    (Right registry, Right ref) ->
      case lookupToken registry ref of
        Right _ -> raw === "konsterna/kvadrat"
        Left (RegistryProblem _) -> property True
        Left _ -> property False
    _ -> property False

propertyTests :: [TestCase]
propertyTests =
  [ -- QuickCheck properties for the pure core
    prop "property: repoRef parse/render round-trip" propRepoRefRoundTrip,
    prop "property: base64 encode/decode round-trip" propBase64RoundTrip,
    prop "property: contents response base64 round-trip" propContentsRoundTrip,
    prop "property: manifest parser is total" propManifestTotal,
    prop "property: registry parser is total" propRegistryParseTotal,
    prop "property: registry refusal is total" propRegistryRefusal
  ]
