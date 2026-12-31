{-# LANGUAGE OverloadedStrings #-}

module RegistryTests (registryTests) where

-- Test suite for the gh-rest-client (custom.gh-rest connector).
-- Written BEFORE the implementation (strict TDD): the first run must
-- fail because the GhRest.* modules do not exist yet.
--
-- No test touches the network or a real credential: pure-core tests
-- plus client orchestration over a scripted fake transport.

import GhRest.Error (ClientError (..))
import GhRest.Registry (TokenEntry (..), lookupToken, mkRepoRef, parseRegistry, repoName, repoOwner, unRepoRef)
import TestSupport

registryTests :: [TestCase]
registryTests =
  [ -- RepoRef parsing (Parse, Don't Validate)
    withRepo (eq "repoRef owner" "konsterna" . repoOwner) "repoRef owner",
    withRepo (eq "repoRef name" "kvadrat" . repoName) "repoRef name",
    withRepo (eq "repoRef roundtrip" "konsterna/kvadrat" . unRepoRef) "repoRef roundtrip",
    isLeft "repoRef rejects missing slash" (mkRepoRef "kvadrat"),
    isLeft "repoRef rejects extra slash" (mkRepoRef "a/b/c"),
    isLeft "repoRef rejects empty owner" (mkRepoRef "/kvadrat"),
    isLeft "repoRef rejects empty name" (mkRepoRef "konsterna/"),
    isLeft "repoRef rejects spaces" (mkRepoRef "konsterna/kva drat"),
    -- Registry
    eq "registry parses token count" (Right 2) (fmap (length . regTokensForTest) (parseRegistry registryJson)),
    withRepo
      ( \r ->
          eq
            "registry lookup verified"
            (Right "custom.gh-rest-kvadrat")
            (fmap teVaultProvider (parseRegistry registryJson >>= \reg -> lookupToken reg r))
      )
      "registry lookup verified",
    eq
      "registry lookup unknown repo refused"
      True
      ( case (parseRegistry registryJson, mkRepoRef "konsterna/nope") of
          (Right reg, Right r) -> case lookupToken reg r of Left (RegistryProblem _) -> True; _ -> False
          _ -> False
      ),
    eq
      "registry lookup unverified refused"
      True
      ( case (parseRegistry registryJson, mkRepoRef "konsterna/stroke") of
          (Right reg, Right r) -> case lookupToken reg r of Left (RegistryProblem _) -> True; _ -> False
          _ -> False
      ),
    isLeft "registry rejects malformed JSON" (parseRegistry "{not json"),
    isLeft "registry rejects missing tokens field" (parseRegistry "{\"version\":1}")
  ]
